use std::{cell::Cell, mem};

use tower_lsp::lsp_types::DiagnosticSeverity;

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
}

impl Parser {
    const STEP_LIMIT: usize = 15_000_000;

    pub fn new(input: Input) -> Self {
        Self { input, pos: 0, events: vec![], steps: 0.into() }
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
        Marker::new(pos)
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
        self.warn(msg);
        self.next_any();
    }

    pub fn warn(&mut self, msg: &str) {
        self.push_event(Event::Diagnostic(msg.into(), DiagnosticSeverity::WARNING));
    }

    pub fn err(&mut self, msg: &str) {
        self.push_event(Event::Diagnostic(
            format!("parsing error: {msg}"),
            DiagnosticSeverity::ERROR,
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

    pub fn err_and_next(&mut self, msg: &str) {
        self.err(msg);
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
}

impl CompletedMarker {
    pub fn new(pos: usize, kind: NodeKind) -> Self {
        Self { pos, kind }
    }

    /// Create a [`Marker`] before `self`
    pub fn precede(&self, p: &mut Parser) -> Marker {
        let new_pos = p.start();

        let Event::Start(_, forward_parent) = &mut p.events[self.pos] else {
            panic!("tried to precede a non-start Marker")
        };
        *forward_parent = Some(new_pos.pos - self.pos);
        new_pos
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
}

impl Marker {
    pub fn new(pos: usize) -> Self {
        Self { pos }
    }

    pub fn complete(self, p: &mut Parser, kind: NodeKind) -> CompletedMarker {
        let event = &mut p.events[self.pos];
        let Event::Start(node_kind, _) = event else {
            panic!("tried to complete a non-start Marker");
        };
        *node_kind = kind;
        p.push_event(Event::Finish);

        CompletedMarker::new(self.pos, kind)
    }

    pub fn abandon(self, p: &mut Parser) {
        if self.pos == p.events.len() - 1 {
            let Event::Start(NodeKind::TOMBSTONE, None) = p.events.pop().unwrap() else {
                panic!("tried to abandon a valid marker");
            };
        }
    }
}

#[derive(Debug, Clone)]
pub enum Event {
    Start(NodeKind, Option<usize>),
    Diagnostic(String, DiagnosticSeverity),
    Token(TokenKind),
    Finish,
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
    pub fn kind(&self, n: usize) -> TokenKind {
        self.tokens[n]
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
mod test {
    use std::{fs, path::Path};

    use crate::{
        ast::AstNode,
        syntax_node::{Node, NodeKind, NodeOrToken, TokenKind},
        tree_builder::{generate_ast, parse_str},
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
