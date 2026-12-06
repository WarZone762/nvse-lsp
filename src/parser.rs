use std::{cell::Cell, mem};

use tower_lsp_server::gen_lsp_types::DiagnosticSeverity;

use self::other::script;
use crate::syntax_node::{NodeKind, TokenKind};

mod expression;
mod other;
mod statement;

use expression::*;
use other::*;
use statement::*;

pub fn parse(input: Input) -> Vec<Event> {
    let mut p = Parser::new(input);
    script(&mut p);

    p.finish()
}

#[derive(Debug)]
pub struct Parser {
    input: Input,
    pos: usize,
    events: Vec<Event>,
    steps: Cell<usize>,
    /// The height of the tallest child of each node that is still open.
    open: Vec<usize>,
    /// Whether the tree got too deep, and the rest of the input was skipped.
    gave_up: bool,
}

impl Parser {
    /// How deep the tree gets, give or take the few nodes a rule opens between
    /// two checks. Whatever walks the tree recurses once per level, so this
    /// bounds the stack that takes: see [`crate::STACK_SIZE`].
    pub const MAX_DEPTH: usize = 256;
    const STEP_LIMIT: usize = 15_000_000;

    pub fn new(input: Input) -> Self {
        Self { input, pos: 0, events: vec![], steps: 0.into(), open: vec![], gave_up: false }
    }

    pub fn finish(self) -> Vec<Event> {
        self.events
    }

    pub fn cur(&self) -> TokenKind {
        self.nth(0)
    }

    pub fn nth(&self, n: usize) -> TokenKind {
        assert!(
            self.steps.get() < Self::STEP_LIMIT,
            "parser step limit exceeded at {:?}@{}",
            self.input.kind(self.pos + n),
            self.pos,
        );
        self.steps.set(self.steps.get() + 1);
        self.input.kind(self.pos + n)
    }

    pub fn more(&self) -> bool {
        !self.at(TokenKind::EOF)
    }

    pub fn at(&self, kind: TokenKind) -> bool {
        self.nth_at(0, kind)
    }

    pub fn nth_at(&self, n: usize, kind: TokenKind) -> bool {
        self.input.kind(self.pos + n) == kind
    }

    pub fn opt(&mut self, kind: TokenKind) -> bool {
        if !self.at(kind) {
            return false;
        }

        self.do_next(kind);
        true
    }

    pub fn start(&mut self) -> Marker {
        let pos = self.events.len();
        self.push_event(Event::Start(NodeKind::TOMBSTONE, None));
        self.open.push(0);
        Marker::new(pos, self.open.len() - 1)
    }

    /// Whether a node can go here. It can't where the tree is as deep as it
    /// gets, and then the rest of the input ends up in an error node. Every
    /// rule that can contain itself asks before it starts.
    pub fn can_nest(&mut self) -> bool {
        self.has_room(0)
    }

    /// Whether a node can go here with children `height` levels tall.
    fn has_room(&mut self, height: usize) -> bool {
        if self.open.len() + height < Self::MAX_DEPTH {
            return true;
        }
        self.give_up();
        false
    }

    fn give_up(&mut self) {
        if self.gave_up {
            return;
        }

        let m = self.start();
        self.err(&format!(
            "nested deeper than {} levels, the rest of the file is skipped",
            Self::MAX_DEPTH
        ));
        while self.more() {
            self.next_any();
        }
        m.complete(self, NodeKind::ERROR);
        // The rules that are still running find the end of the file where
        // they expect a token, which isn't worth an error from each of them.
        self.gave_up = true;
    }

    /// Assert the current token is `kind` and advance
    pub fn next(&mut self, kind: TokenKind) {
        if !self.opt(kind) {
            panic!("unexpected token: expected '{kind}', got '{}'", self.cur())
        }
    }

    pub fn next_any(&mut self) {
        let kind = self.cur();
        if kind == TokenKind::EOF {
            return;
        }
        self.do_next(kind);
    }

    pub fn warn_and_next(&mut self, msg: &str) {
        self.push_event(Event::Diagnostic(
            msg.into(),
            DiagnosticSeverity::Warning,
            DiagnosticAt::Token,
        ));
        self.next_any();
    }

    pub fn warn(&mut self, msg: &str) {
        self.push_event(Event::Diagnostic(
            msg.into(),
            DiagnosticSeverity::Warning,
            DiagnosticAt::Gap,
        ));
    }

    /// An error for what is missing where the parser is.
    pub fn err(&mut self, msg: &str) {
        self.report(msg, DiagnosticAt::Gap);
    }

    /// An error for the current token, which doesn't belong where it is.
    pub fn unexpected(&mut self, msg: &str) {
        self.report(msg, DiagnosticAt::Token);
    }

    fn report(&mut self, msg: &str, at: DiagnosticAt) {
        if self.gave_up {
            return;
        }
        self.push_event(Event::Diagnostic(
            format!("parsing error: {msg}"),
            DiagnosticSeverity::Error,
            at,
        ));
    }

    /// Advance and return `true` if the current token is `kind`, otherwise emit
    /// an error and return `false`
    pub fn expect(&mut self, kind: TokenKind) -> bool {
        if self.opt(kind) {
            return true;
        }
        self.err(&format!("expected '{kind}'"));
        false
    }

    /// An error for the current token, which is skipped.
    pub fn err_and_next(&mut self, msg: &str) {
        self.unexpected(msg);
        self.next_any();
    }

    fn do_next(&mut self, kind: TokenKind) {
        self.pos += 1;
        self.steps = 0.into();
        self.push_event(Event::Token(kind));
    }

    pub fn push_event(&mut self, event: Event) {
        self.events.push(event);
    }
}

#[derive(Debug, Clone, Copy)]
pub struct CompletedMarker {
    pos: usize,
    kind: NodeKind,
    /// How many levels of nodes it has, counting itself.
    height: usize,
}

impl CompletedMarker {
    pub fn new(pos: usize, kind: NodeKind, height: usize) -> Self {
        Self { pos, kind, height }
    }

    /// Create a [`Marker`] before `self`, unless a node around `self` would
    /// make the tree too deep, see [`Parser::can_nest`]
    pub fn precede(&self, p: &mut Parser) -> Option<Marker> {
        if !p.has_room(self.height) {
            return None;
        }
        let new_pos = p.start();
        p.open[new_pos.depth] = self.height;

        let Event::Start(_, forward_parent) = &mut p.events[self.pos] else {
            panic!("tried to precede a non-start Marker")
        };
        *forward_parent = Some(new_pos.pos - self.pos);
        Some(new_pos)
    }

    /// Extend `self` to the left until `m`
    pub fn extend_to(self, p: &mut Parser, m: Marker) -> CompletedMarker {
        let Event::Start(_, forward_parent) = &mut p.events[self.pos] else {
            panic!("tried to extend_to a non-start Marker")
        };
        *forward_parent = Some(self.pos - m.pos);
        self
    }
}

#[derive(Debug, Clone, Copy)]
pub struct Marker {
    pos: usize,
    /// How many nodes were open when it started.
    depth: usize,
}

impl Marker {
    pub fn new(pos: usize, depth: usize) -> Self {
        Self { pos, depth }
    }

    pub fn complete(self, p: &mut Parser, kind: NodeKind) -> CompletedMarker {
        let event = &mut p.events[self.pos];
        let Event::Start(node_kind, _) = event else {
            panic!("tried to complete a non-start Marker");
        };
        *node_kind = kind;
        p.push_event(Event::Finish);

        // A marker that started inside this one and never completed makes no
        // node, so what it contains is this node's.
        let height = 1 + p.open.drain(self.depth..).max().unwrap_or(0);
        if let Some(parent) = p.open.last_mut() {
            *parent = height.max(*parent);
        }

        CompletedMarker::new(self.pos, kind, height)
    }

    pub fn abandon(self, p: &mut Parser) {
        if self.pos == p.events.len() - 1 {
            let Event::Start(NodeKind::TOMBSTONE, None) = p.events.pop().unwrap() else {
                panic!("tried to abandon a valid marker");
            };
            p.open.truncate(self.depth);
        }
    }
}

#[derive(Debug, Clone)]
pub enum Event {
    Start(NodeKind, Option<usize>),
    Diagnostic(String, DiagnosticSeverity, DiagnosticAt),
    Token(TokenKind),
    Finish,
}

/// What a diagnostic is about, which is where it is shown.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DiagnosticAt {
    /// The place that the parser is at, after the last token it took.
    Gap,
    /// The next token.
    Token,
}

impl Event {
    pub fn take(&mut self) -> Self {
        mem::replace(self, Event::Start(NodeKind::TOMBSTONE, None))
    }
}

#[derive(Debug, Clone)]
pub struct Input {
    tokens: Vec<TokenKind>,
}

impl Input {
    /// The kind of the `n`th token, which past the last one is `EOF`: the
    /// rules look ahead without checking how much input is left.
    pub fn kind(&self, n: usize) -> TokenKind {
        self.tokens.get(n).copied().unwrap_or(TokenKind::EOF)
    }
}

impl FromIterator<TokenKind> for Input {
    fn from_iter<T: IntoIterator<Item = TokenKind>>(iter: T) -> Self {
        Self {
            tokens: iter
                .into_iter()
                .filter(|x| !matches!(x, TokenKind::WHITESPACE | TokenKind::COMMENT))
                .collect(),
        }
    }
}

#[cfg(test)]
pub mod test {
    use std::{fs, path::Path};

    use super::Parser;
    use crate::{
        ast::AstNode,
        doc::LineIndex,
        syntax_node::{Node, NodeKind, NodeOrToken, TokenKind},
        tree_builder::{Diagnostic, generate_ast, parse_str},
    };

    test_each_file::test_each_path! { in "./test_data/new_compiler/cases" => test_new }

    fn test_new(path: &Path) {
        let test_name = path
            .file_stem()
            .expect("invalid file name")
            .to_str()
            .expect("failed to convert path to UTF-8");

        let test_dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("test_data").join("new_compiler");
        let ast_dir = test_dir.join("ast");
        let case_dir = test_dir.join("cases");

        let relative_path = path
            .parent()
            .expect("failed to get test case parent directory")
            .strip_prefix(&case_dir)
            .expect("failed to get relative test path");

        let case = case_dir.join(relative_path).join(format!("{test_name}.gek"));
        let ast = ast_dir.join(relative_path).join(format!("{test_name}.ast"));

        let text = fs::read_to_string(&case).expect("failed to read test file");

        // The tests of the formatter and of the type checker pass over a
        // fixture that doesn't parse, so every one of them has to.
        let diagnostics = parse_str(&text).1;
        if !diagnostics.is_empty() {
            let lines = LineIndex::new(&text);
            let line = |x: &Diagnostic| lines.pos_at(x.offset).line + 1;
            let errors = diagnostics.iter().map(|x| format!("{}: {}", line(x), x.msg));
            panic!("{case:?} doesn't parse:\n{}", errors.collect::<Vec<_>>().join("\n"));
        }

        let tree = generate_ast(&text);
        #[cfg(target_os = "windows")]
        let tree = strip_range(&tree.replace("\\r\\n", "\\n").replace("\r\n", "\n"));
        let must = fs::read_to_string(&ast).expect("failed to read ast file");
        #[cfg(target_os = "windows")]
        let must = strip_range(&must.replace("\\r\\n", "\\n").replace("\r\n", "\n"));
        if tree != must {
            panic!(
                "{case:?}:\n\n{}",
                similar_asserts::SimpleDiff::from_str(&must, &tree, "old", "new",)
            )
        }
    }

    // strip node offset range on Windows because CRLF messes them up
    fn strip_range(string: &str) -> String {
        let mut buf = String::new();
        let mut chars = string.chars();
        while let Some(c) = chars.next() {
            if c == '@' {
                buf.push(loop {
                    if let Some(c) = chars.next()
                        && (c == ' ' || c == '\n')
                    {
                        break c;
                    }
                });
            } else {
                buf.push(c);
            }
        }
        buf
    }

    fn find(node: &Node, kind: NodeKind) -> Option<&Node> {
        if node.kind == kind {
            return Some(node);
        }
        node.children.iter().filter_map(|x| x.node()).find_map(|x| find(x, kind))
    }

    /// A script for every way a rule contains itself, each nested `n` times.
    pub fn nested_scripts(n: usize) -> Vec<String> {
        let nest = |open: &str, inner: &str, close: &str| {
            format!("{}{inner}{}", open.repeat(n), close.repeat(n))
        };
        let exprs = [
            nest("(", "1", ")"),
            nest("!", "1", ""),
            nest("", "1", " + 1"),
            nest("y = ", "1", ""),
            nest("", "a", " ? 1 : 2"),
            nest("a ? 1 : (", "2", ")"),
            nest("", "f", "()"),
            nest("", "f", ".a"),
            nest("", "f", "[0]"),
            nest("", "f", "++"),
            nest("f(", "1", ")"),
            nest("[", "1", "]"),
            nest("{1::", "2", "}"),
            nest("fn () -> ", "1", ""),
            nest("fn () { return ", "1", "; }"),
            nest("\"${", "1", "}\""),
        ];
        let stmts = [
            nest("{", "", "}"),
            nest("if (x) {", "", "}"),
            nest("if (x) {} else ", "{}", ""),
            nest("while (x) {", "", "}"),
            format!("for ({} in x) {{}}", nest("[", "int a", "]")),
        ];

        let exprs = exprs.iter().map(|x| format!("x = {x};"));
        exprs.chain(stmts).map(|x| format!("name a; fn () {{ {x} }}")).collect()
    }

    fn depth(node: &Node) -> usize {
        1 + node.children.iter().filter_map(|x| x.node()).map(|x| depth(x)).max().unwrap_or(0)
    }

    #[test]
    fn a_tree_is_only_so_deep() {
        for text in nested_scripts(Parser::MAX_DEPTH / 4) {
            let (_, diagnostics) = parse_str(&text);
            assert!(diagnostics.is_empty(), "{text}: {diagnostics:?}");
        }

        for text in nested_scripts(10 * Parser::MAX_DEPTH) {
            let start = &text[..40];
            let (script, diagnostics) = parse_str(&text);
            // A rule opens a few nodes between two checks, and what is cut
            // off is in a node as well.
            assert!(depth(script.syntax()) <= Parser::MAX_DEPTH + 4, "{start}");
            assert_eq!(diagnostics.len(), 1, "{start}: {diagnostics:?}");
            assert!(diagnostics[0].msg.contains("nested deeper"), "{start}: {diagnostics:?}");

            let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
            assert_eq!(tokens, text);
        }
    }

    fn messages(text: &str) -> Vec<String> {
        parse_str(text).1.into_iter().map(|x| x.msg).collect()
    }

    /// What each syntax error covers of the text.
    fn covered(text: &str) -> Vec<String> {
        let cover = |x: Diagnostic| text.chars().skip(x.offset as usize).take(x.len as usize);
        parse_str(text).1.into_iter().map(|x| cover(x).collect()).collect()
    }

    #[test]
    fn an_error_for_a_token_covers_the_token() {
        assert_eq!(covered("name a; garbage fn () {}"), ["garbage"]);
        assert_eq!(covered("name a; fn   helper() {}"), ["helper"]);
        assert_eq!(covered("name a; fn () { x = /* c */ ]; }"), ["]"]);
        assert_eq!(covered("name a; fn () { int   5; }"), ["5"]);
        assert_eq!(covered("name a; fn () { for ([int k,   +] in a) {} }"), ["+"]);
        // Offsets count characters.
        assert_eq!(covered("name a; // привет\n  привет fn () {}"), ["привет"]);
    }

    #[test]
    fn an_error_for_what_is_missing_is_where_it_would_be() {
        assert_eq!(covered("name a; fn () { x = 1   }"), [" "]);
        assert_eq!(covered("name a; fn () { x = (1; }"), [";"]);
        assert_eq!(covered("name a; fn () { fn   (int x) {}; }"), [" "]);

        // The end of the file has no token to cover.
        let text = "name a; fn () { x = ";
        let end = text.trim_end().len() as u32;
        assert!(parse_str(text).1.iter().all(|x| x.offset >= end && x.len == 1));
    }

    #[test]
    fn a_function_outside_of_a_block_has_no_name() {
        assert_eq!(messages("name a; fn (int x) {} GameMode {}"), [""; 0]);
        // The rest of the function and of the script still parses.
        assert_eq!(messages("name a; fn foo(int x) { x = 1; } GameMode {}"), ["parsing error: a \
                                                                               function outside \
                                                                               of a block can't \
                                                                               have a name"]);
    }

    #[test]
    fn a_function_in_a_block_is_a_statement_with_a_name() {
        assert_eq!(messages("name a; fn () { fn foo(int x) {}; foo(1); }"), [""; 0]);
        assert_eq!(messages("name a; fn () { fn foo(int x) {} foo(1); }"), [
            "parsing error: expected ';'"
        ]);
        assert_eq!(messages("name a; fn () { fn (int x) {}; foo(1); }"), ["parsing error: \
                                                                           expected the name of \
                                                                           the function"]);
    }

    #[test]
    fn rules_look_past_the_end_of_the_file() {
        // `for` looks two tokens ahead for an `in`.
        let (_, diagnostics) = parse_str("name a; fn () { for (int");
        assert!(!diagnostics.is_empty());
    }

    #[test]
    fn an_interpolation_ends_at_its_brace() {
        for string in ["\"${a b}\"", "\"${a b + \"c\"} d\"", "\"${a {1::2}} ${b}\""] {
            let text = format!("name a; fn () {{ x = {string}; y = 1; }} fn () {{}}");
            let (script, diagnostics) = parse_str(&text);
            let node = find(script.syntax(), NodeKind::STR_EXPR).expect("no string");
            assert_eq!(&text[node.offset as usize..node.end() as usize], string);
            // What the expression is missing, and nothing after it.
            assert_eq!(diagnostics.len(), 1, "{string}: {diagnostics:?}");
        }
    }

    #[test]
    fn an_open_interpolation_leaves_the_statements_after_it() {
        // The lexer ends the interpolation at the `}` of a block.
        for stmts in ["foo(1); if (c) { bar(); }", "if (c) { bar(); } foo(1);"] {
            let text = format!("name a; fn () {{ x = \"${{a\n{stmts} }}");
            let (script, _) = parse_str(&text);
            assert!(find(script.syntax(), NodeKind::IF_STMT).is_some(), "{stmts}");
            let call = find(script.syntax(), NodeKind::CALL_EXPR).expect("no call");
            assert!(find(call, NodeKind::ERROR).is_none(), "{stmts}");
        }
    }

    #[test]
    fn an_empty_node_ends_where_it_starts() {
        let text = "name a; fn () { x = 1 +";
        let (script, _) = parse_str(text);
        let operand = find(script.syntax(), NodeKind::ERROR).expect("no error node");
        assert!(operand.children.is_empty());
        assert_eq!((operand.offset, operand.end()), (text.len() as u32, text.len() as u32));
    }

    fn group(node: &Node, text: &str, buf: &mut String) {
        let is_operator =
            matches!(node.kind, NodeKind::BIN_EXPR | NodeKind::TERNARY_EXPR | NodeKind::UNARY_EXPR);
        if is_operator {
            buf.push('(');
        }
        for child in &node.children {
            match child {
                NodeOrToken::Node(x) => group(x, text, buf),
                NodeOrToken::Token(x) if x.kind == TokenKind::WHITESPACE => (),
                NodeOrToken::Token(x) if matches!(x.kind, TokenKind::IN_KW | TokenKind::NOT_KW) => {
                    buf.push_str(&format!(" {} ", x.text(text)));
                }
                NodeOrToken::Token(x) => buf.push_str(x.text(text)),
            }
        }
        if is_operator {
            buf.push(')');
        }
    }

    fn parse_expr(expr: &str) -> (String, usize) {
        let text = format!("name a; fn () {{ {expr}; }}");
        let (script, diagnostics) = parse_str(&text);

        let mut buf = String::new();
        if let Some(stmt) = find(script.syntax(), NodeKind::EXPR_STMT) {
            group(stmt, &text, &mut buf);
        }
        (buf.trim_end_matches(';').replace("  ", " "), diagnostics.len())
    }

    /// The expression with each operator and its operands in parentheses.
    fn grouped(expr: &str) -> String {
        let (grouped, errors) = parse_expr(expr);
        assert_eq!(errors, 0, "{expr}");
        grouped
    }

    fn errors(expr: &str) -> usize {
        parse_expr(expr).1
    }

    #[test]
    fn ternaries_group_like_nvse() {
        assert_eq!(grouped("a ? b : c ? d : e"), "((a?b:c)?d:e)");
        assert_eq!(grouped("a || b ? c || d : e || f"), "((a||b)?(c||d):(e||f))");
        assert_eq!(grouped("x = a ? b : c"), "(x=(a?b:c))");
        assert_eq!(grouped("a ? (b ? c : d) : e"), "(a?((b?c:d)):e)");
        assert!(errors("a ? b ? c : d : e") > 0);
    }

    #[test]
    fn assignments_group_to_the_right() {
        assert_eq!(grouped("a = b = c"), "(a=(b=c))");
        assert_eq!(grouped("a += b = c ? d : e"), "(a+=(b=(c?d:e)))");
        assert_eq!(grouped("a - b - c"), "((a-b)-c)");
    }

    #[test]
    fn pairs_bind_tighter_than_other_operators() {
        assert_eq!(grouped("a :: b + c"), "((a::b)+c)");
        assert_eq!(grouped("a * b :: c"), "(a*(b::c))");
        assert_eq!(grouped("a || b :: c"), "(a||(b::c))");
        assert_eq!(grouped("-a :: b"), "((-a)::b)");
        assert_eq!(grouped("a :: b :: c"), "((a::b)::c)");
        assert_eq!(
            grouped("x = {\"k\" :: -1, \"l\" :: a.b(c)[0]}"),
            "(x={\"k\"::(-1),\"l\"::a.b(c)[0]})"
        );
    }

    #[test]
    fn in_binds_between_bitwise_or_and_comparison() {
        assert_eq!(grouped("a == b in c"), "(a==(b in c))");
        assert_eq!(grouped("a | b in c"), "((a|b) in c)");
        assert_eq!(grouped("!a not in b"), "((!a) not in b)");
        // A list ends the operand, and anything else runs on.
        assert_eq!(grouped("a in [1, 2] == b"), "((a in [1,2])==b)");
        assert_eq!(grouped("a in b == c ? d : e"), "(a in ((b==c)?d:e))");
    }

    #[test]
    fn in_only_takes_looser_operators_after_it() {
        assert_eq!(grouped("a in [1] == b || c"), "(((a in [1])==b)||c)");
        assert_eq!(grouped("a in [1] ? b : c"), "((a in [1])?b:c)");
        assert!(errors("a in [1] + 2") > 0);
        assert!(errors("a in [1] in [2]") > 0);
        assert!(errors("a == b in [1] + 2") > 0);
        assert!(errors("a ? b : c in [1] | d") > 0);
    }

    #[test]
    fn ternaries_can_leave_out_their_true_branch() {
        assert_eq!(grouped("a ?: b"), "(a?:b)");
        assert_eq!(grouped("a ?: b ?: c"), "((a?:b)?:c)");
        assert_eq!(grouped("x = a || b ?: c || d"), "(x=((a||b)?:(c||d)))");
    }
}
