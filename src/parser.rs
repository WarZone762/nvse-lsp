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

/// Whether the last `len` tokens of an input go where they are, which is how
/// a word is known to fit where it is typed. The parser takes each of them
/// for what the lexer does, doesn't skip it, and has no error from when it
/// first looks at them until it has taken them all: an error before that is
/// there whatever they are, and one after it is for what follows them.
pub fn takes_last(input: Input, len: usize) -> bool {
    let first = input.tokens.len() - len;
    let mut p = Parser::new(input);
    p.watched = Some(first);
    script(&mut p);

    let tokens = &p.input.tokens;
    let seen_at = p.seen_at.get();
    // How many tokens the parser took so far, and the nodes that it has open.
    let mut taken = 0;
    let mut open = vec![];

    for (i, event) in p.events.iter().enumerate() {
        match event {
            Event::Start(kind, _) => open.push(*kind),
            Event::Finish => _ = open.pop(),
            Event::Diagnostic(_, DiagnosticSeverity::Error, _)
                if seen_at.is_some_and(|x| i >= x) =>
            {
                return false;
            }
            Event::Diagnostic(..) => (),
            Event::Token(kind) => {
                // The events are in the order that the parser made them,
                // in which a node that goes around an earlier one starts
                // after it. A node of what the parser skips is none of
                // those and has no node in it, so a token is in one when
                // that is the last node that was opened.
                let is_skipped = open.last() == Some(&NodeKind::ERROR);
                if taken >= first && (*kind != tokens[taken] || is_skipped) {
                    return false;
                }
                taken += 1;
                if taken == tokens.len() {
                    return true;
                }
            }
        }
    }
    false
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
    /// How many `(`, `[` and `{` are open, each of which a rule waits to
    /// close.
    unclosed: [u32; 3],
    /// The token that the string the parser is in ends before, see
    /// [`Self::start_string`].
    string_end: usize,
    /// The first of the tokens that [`takes_last`] asks about, if it is what
    /// the parser runs for.
    watched: Option<usize>,
    /// How many events there were when a rule first looked at one of those
    /// tokens.
    seen_at: Cell<Option<usize>>,
}

impl Parser {
    /// How deep the tree gets, give or take the few nodes a rule opens between
    /// two checks. Whatever walks the tree recurses once per level, so this
    /// bounds the stack that takes: see [`crate::STACK_SIZE`].
    pub const MAX_DEPTH: usize = 256;
    const STEP_LIMIT: usize = 15_000_000;

    pub fn new(input: Input) -> Self {
        Self {
            input,
            pos: 0,
            events: vec![],
            steps: 0.into(),
            open: vec![],
            gave_up: false,
            unclosed: [0; 3],
            string_end: usize::MAX,
            watched: None,
            seen_at: None.into(),
        }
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
            self.kind(n),
            self.pos,
        );
        self.steps.set(self.steps.get() + 1);
        self.kind(n)
    }

    /// The kind of the `n`th token from here, which is the end of the input
    /// past the end of the string that the parser is in.
    fn kind(&self, n: usize) -> TokenKind {
        let pos = self.pos + n;
        if pos >= self.string_end {
            return TokenKind::EOF;
        }
        if self.watched.is_some_and(|x| pos >= x) && self.seen_at.get().is_none() {
            self.seen_at.set(Some(self.events.len()));
        }
        self.input.kind(pos)
    }

    /// Starts a string at its quote, which the string ends with the line of:
    /// what the lexer reads after it is code, whatever the string has open.
    /// So every rule in the string is at the end of its input there, and the
    /// rule that the string is in goes on with that code.
    ///
    /// Returns whether the string is in no other one, which is when to
    /// [end](Self::end_string) it.
    pub fn start_string(&mut self) -> bool {
        if self.string_end != usize::MAX {
            return false;
        }
        self.string_end = self.input.string_end(self.pos);
        true
    }

    pub fn end_string(&mut self) {
        self.string_end = usize::MAX;
    }

    pub fn more(&self) -> bool {
        !self.at(TokenKind::EOF)
    }

    pub fn at(&self, kind: TokenKind) -> bool {
        self.nth_at(0, kind)
    }

    pub fn nth_at(&self, n: usize, kind: TokenKind) -> bool {
        self.kind(n) == kind
    }

    /// Whether the parser is at a name. A word that is a keyword in one
    /// place is a name in every other one.
    pub fn at_name(&self) -> bool {
        self.nth_at_name(0)
    }

    pub fn nth_at_name(&self, n: usize) -> bool {
        let kind = self.kind(n);
        kind == TokenKind::IDENT || kind.is_contextual()
    }

    /// Assert the current token is a name and advance. The token is an
    /// identifier in the tree, whatever the lexer took it for.
    pub fn next_name(&mut self) {
        assert!(self.at_name(), "unexpected token: expected a name, got '{}'", self.cur());
        self.do_next(TokenKind::IDENT);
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
        // All of it, also past the end of a string that the parser is in.
        self.end_string();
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

    #[expect(dead_code)]
    pub fn warn_and_next(&mut self, msg: &str) {
        self.push_event(Event::Diagnostic(
            msg.into(),
            DiagnosticSeverity::Warning,
            DiagnosticAt::Token,
        ));
        self.next_any();
    }

    #[expect(dead_code)]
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

    /// An error for the current token, which doesn't belong where it is. The
    /// end of the input has none, and neither has the end of a string, where
    /// the next token is one that the parser doesn't look at.
    pub fn unexpected(&mut self, msg: &str) {
        let at = if self.more() { DiagnosticAt::Token } else { DiagnosticAt::Gap };
        self.report(msg, at);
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

    /// An error for the current token, which doesn't belong where it is. It
    /// is skipped, unless a rule around this one may be waiting for it: then
    /// the error node is empty, and that rule goes on with the token. The
    /// error is for what is missing before the token then, and is where
    /// that would be, unless no rule takes the token: see
    /// [`Self::blame_token`].
    pub fn err_recover(&mut self, msg: &str) -> CompletedMarker {
        let m = self.start();
        if self.ends_recovery(self.cur()) {
            self.err(msg);
        } else {
            self.unexpected(msg);
            self.next_any();
        }
        m.complete(self, NodeKind::ERROR)
    }

    /// Whether a token is one that an error leaves where it is: what closes
    /// a list, a statement or a block that is open, and what starts the next
    /// statement.
    fn ends_recovery(&self, kind: TokenKind) -> bool {
        use TokenKind::*;

        let [parens, brackets, braces] = self.unclosed;
        match kind {
            EOF | LBRACK | SEMICOLON | COMMA | RARROW | QUOTE_DOUBLE => true,
            RPAREN => parens > 0,
            RSQ_BRACK => brackets > 0,
            RBRACK => braces > 0,
            _ => kind.is_type() || (kind.is_keyword() && !kind.is_contextual()),
        }
    }

    /// Makes the errors that there are since `events` ones for the current
    /// token. They are of a rule that took no token, and are for what is
    /// missing before this one, which no rule takes: it is what doesn't
    /// belong.
    pub fn blame_token(&mut self, events: usize) {
        for event in &mut self.events[events..] {
            if let Event::Diagnostic(_, _, at) = event {
                *at = DiagnosticAt::Token;
            }
        }
    }

    fn do_next(&mut self, kind: TokenKind) {
        let [parens, brackets, braces] = &mut self.unclosed;
        match kind {
            TokenKind::LPAREN => *parens += 1,
            TokenKind::LSQ_BRACK => *brackets += 1,
            TokenKind::LBRACK | TokenKind::DOLLAR_LBRACK => *braces += 1,
            TokenKind::RPAREN => *parens = parens.saturating_sub(1),
            TokenKind::RSQ_BRACK => *brackets = brackets.saturating_sub(1),
            TokenKind::RBRACK => *braces = braces.saturating_sub(1),
            _ => (),
        }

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

    #[expect(dead_code)]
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
    /// The first token after each line that a string ended with.
    string_ends: Vec<usize>,
}

impl Input {
    /// The tokens that the parser reads of the ones of a text, which is all
    /// but the whitespace and the comments. `string_ends` are the ones of
    /// [`crate::lexer::Lexer::string_ends`], which count those too.
    pub fn new(kinds: impl IntoIterator<Item = TokenKind>, string_ends: &[usize]) -> Self {
        let mut input = Self { tokens: vec![], string_ends: vec![] };
        let mut ends = string_ends.iter().peekable();
        for (i, kind) in kinds.into_iter().enumerate() {
            if matches!(kind, TokenKind::WHITESPACE | TokenKind::COMMENT) {
                continue;
            }
            while ends.next_if(|x| **x <= i).is_some() {
                input.string_ends.push(input.tokens.len());
            }
            input.tokens.push(kind);
        }
        input.string_ends.dedup();
        input
    }

    /// The kind of the `n`th token, which past the last one is `EOF`: the
    /// rules look ahead without checking how much input is left.
    pub fn kind(&self, n: usize) -> TokenKind {
        self.tokens.get(n).copied().unwrap_or(TokenKind::EOF)
    }

    /// The token that a string ends before at the latest, by the token of
    /// its quote: the first one after its line, if another string ended with
    /// that, which is the string itself if it wasn't closed.
    fn string_end(&self, quote: usize) -> usize {
        let next = self.string_ends.partition_point(|x| *x <= quote);
        self.string_ends.get(next).copied().unwrap_or(usize::MAX)
    }
}

#[cfg(test)]
pub mod test {
    use std::{fs, path::Path};

    use tower_lsp_server::gen_lsp_types::DiagnosticSeverity;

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
    #[cfg(target_os = "windows")]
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
            nest("", "f", ".a()"),
            nest("", "f", ".a"),
            nest("", "f", "[0]"),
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
        ];

        let exprs = exprs.iter().map(|x| format!("x = {x};"));
        exprs.chain(stmts).map(|x| format!("name a; fn () {{ {x} }}")).collect()
    }

    /// A script for every rule that contains itself only in an error, each
    /// nested `n` times.
    fn nested_errors(n: usize) -> Vec<String> {
        let stmts = [
            format!("x = f{};", "()".repeat(n)),
            format!("for ({}int a{} in x) {{}}", "[".repeat(n), "]".repeat(n)),
        ];
        stmts.iter().map(|x| format!("name a; fn () {{ {x} }}")).collect()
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

        for text in nested_errors(10 * Parser::MAX_DEPTH) {
            let start = &text[..40];
            let (script, diagnostics) = parse_str(&text);
            assert!(depth(script.syntax()) <= Parser::MAX_DEPTH + 4, "{start}");
            assert!(diagnostics.iter().any(|x| x.msg.contains("nested deeper")), "{start}");

            let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
            assert_eq!(tokens, text);
        }
    }

    #[test]
    fn a_tree_that_is_too_deep_in_a_string_skips_the_rest_of_the_file() {
        // The string ends with its line, and what is skipped doesn't.
        let nested = "(".repeat(10 * Parser::MAX_DEPTH);
        let text = format!("name a; fn () {{ x = \"${{{nested}\n y = ;\n }}");
        let (script, diagnostics) = parse_str(&text);

        let skipped = script.syntax().leaves().find(|x| x.text(&text) == "y").expect("no `y`");
        assert_eq!(skipped.parent().expect("no parent").kind, NodeKind::ERROR);
        let messages = diagnostics.iter().map(|x| x.msg.as_str()).collect::<Vec<_>>();
        assert_eq!(messages.len(), 2, "{messages:?}");
        assert!(messages.iter().any(|x| x.contains("nested deeper")), "{messages:?}");
        assert!(messages.iter().any(|x| x.contains("a string can't span lines")), "{messages:?}");

        let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
        assert_eq!(tokens, text);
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
        assert_eq!(covered("name a; fn () { x = // c\n ]; }"), ["]"]);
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

        // That is after the last token, whatever follows it: the operand of
        // an operator that ends a line is missing on that line.
        assert_eq!(covered("name a; fn () { x = 1 +\n if (c) {} }"), ["\n", "\n"]);
        assert_eq!(covered("name a; fn () { if (c) // d\n x = 1; }"), [" "]);
        assert_eq!(covered("name a; fn () { x = (1 +  ); }"), [" "]);
        assert_eq!(covered("name a; fn () { foo(1,  , 2); }"), [" "]);
        // A token that no rule takes is what doesn't belong, wherever the
        // last token before it is.
        assert_eq!(covered("name a; fn () { x = 1;\n\n else {} }"), ["else"]);
        assert_eq!(covered("name a; fn () { if (a) foo(); else bar(); }")[1..], ["else"]);
        assert_eq!(covered("name a; fn () { foo(fn () { ) }); }"), [")"]);
        assert_eq!(covered("name a; fn () { x = 1; , y = 2; }"), [","]);
        assert_eq!(covered("name a; fn () { match (x) {\n -> {} } }")[0], "->");
        assert_eq!(covered("name a; fn () { int name; }"), [" ", " ", "name"]);
        // And the end of a string is the end of its line, where the errors
        // of what the string has open are.
        assert_eq!(covered("name a; fn () { x = \"v: ${b +\n foo(); }"), ["\n"; 5]);
        assert_eq!(covered("name a; fn () { x = \"v: ${f(\n foo(); }"), ["\n"; 5]);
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

    /// The errors of the items of a script, without what all of them start
    /// with.
    fn item_errors(items: &str) -> Vec<String> {
        let errors = messages(&format!("name a; {items}")).into_iter();
        errors.map(|x| x.trim_start_matches("parsing error: ").to_string()).collect()
    }

    /// The errors of the statements of a function.
    fn stmt_errors(stmts: &str) -> Vec<String> {
        item_errors(&format!("fn () {{ {stmts} }}"))
    }

    const NO_ITEM: &str =
        "expected a variable declaration, a block type (GameMode, MenuMode, ...) or 'fn'";

    #[test]
    fn numbers_and_null_are_literals() {
        assert_eq!(stmt_errors("int a = 0xFF + 0b101 + 1e5; ref r = null; r = NULL;"), [""; 0]);
        // And no names.
        assert_eq!(stmt_errors("int null;"), ["expected an identifier"]);
    }

    #[test]
    fn bool_is_a_type() {
        let items = "bool g; fn (bool a) { bool b = true; for (bool c in d) {} }";
        assert_eq!(item_errors(items), [""; 0]);
    }

    #[test]
    fn versions_are_items() {
        let items =
            r#"#version("nvse", 6, 3, 5) #VERSION("JIP LN NVSE", 57) fn () {} #version("nvse", 6)"#;
        assert_eq!(item_errors(items), [""; 0]);
        assert_eq!(item_errors(r#"#version("nvse", 6); fn () {}"#), [NO_ITEM]);
        assert_eq!(item_errors(r#"#version("nvse") fn () {}"#), [
            "expected ','",
            "expected a version number"
        ]);
        assert_eq!(item_errors(r#"#version("nvse", 1, 2, 3, 4) fn () {}"#), [
            "expected ')'",
            NO_ITEM
        ]);
        assert_eq!(item_errors(r#"#include("nvse", 1) fn () {}"#), ["expected 'version'"]);

        // Only NVSE has more than one number.
        assert_eq!(item_errors(r#"#version("NVSE", 6, 3) #version("JIP LN NVSE", 57)"#), [""; 0]);
        let items = r#"#version("JIP LN NVSE", 57, 30) fn () {}"#;
        assert_eq!(item_errors(items), ["the version of a plugin is one number"]);
        assert_eq!(covered(&format!("name a; {items}")), ["30"]);
        assert!(!stmt_errors(r#"#version("nvse", 6)"#).is_empty());

        // The name of a plugin is all there, and nothing else.
        assert_eq!(item_errors(r#"#version("", 6)"#), ["expected the name of a plugin"]);
        let items = r#"#version("nv${x}se", 6)"#;
        assert_eq!(item_errors(items), ["the name of a plugin can't have an interpolation"]);
        assert_eq!(covered(&format!("name a; {items}")), [r#""nv${x}se""#]);
    }

    #[test]
    fn the_text_of_a_script_starts_with_name() {
        let before = |what: &str| {
            format!(
                "parsing error: 'name' has to be the first thing in a script, and {what} is \
                 before it: xNVSE takes a text that starts with anything else for a script in the \
                 old syntax"
            )
        };
        for (start, what) in [
            ("// A header.\n", "a comment"),
            ("\n", "whitespace"),
            (" ", "whitespace"),
            ("\t// A header.\n ", "a comment"),
            ("\u{feff}", "a byte order mark"),
            ("\u{feff}// A header.\n", "a byte order mark"),
        ] {
            let text = format!("{start}name a; fn () {{}}");
            assert_eq!(messages(&text), [before(what)], "{text:?}");
            // A space has nothing to show an error on.
            assert_eq!(covered(&text), ["name"], "{text:?}");
            // Nothing of the text is lost.
            let (script, _) = parse_str(&text);
            let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
            assert_eq!(tokens, text);
        }
        // NVSE has no block comments, and that is not all.
        assert_eq!(messages("/* A header. */ name a; fn () {}"), [
            "parsing error: block comments are not supported, use '//'".to_string(),
            before("a comment")
        ]);

        // xNVSE takes it in any case.
        for text in ["name a; fn () {}", "Name a; fn () {}", "NAME a; fn () {}"] {
            assert_eq!(messages(text), [""; 0], "{text}");
        }
        // A script without it has the error of that.
        assert_eq!(messages("// A header.\nfn () {}")[0], "parsing error: expected 'name'");
        assert!(!messages("// A header.\nfn () {}").iter().any(|x| x.contains("first thing")));
        // Only the start of a text has a byte order mark.
        assert_eq!(covered("name a;\u{feff} fn () {}"), ["\u{feff}"]);
    }

    #[test]
    fn keywords_of_one_place_are_names_in_every_other_one() {
        assert_eq!(messages("name OnSell; fn () {}"), [""; 0]);
        let stmts =
            "int GameMode = 1; GameMode = MenuMode(1012) + version.Function; fn OnHit() {};";
        assert_eq!(stmt_errors(stmts), [""; 0]);
        assert_eq!(item_errors("int OnHit, version; fn (int Function) {}"), [""; 0]);

        // They are identifiers in the tree.
        let (script, _) = parse_str("name a; fn () { GameMode = version; }");
        assert!(!script.syntax().leaves().any(|x| x.kind.is_contextual()));
        // And what they are where they are that.
        let (script, _) = parse_str("name a; #version(\"nvse\", 6) GameMode {}");
        let kinds = script.syntax().leaves().map(|x| x.kind).collect::<Vec<_>>();
        assert!(kinds.contains(&TokenKind::VERSION_KW) && kinds.contains(&TokenKind::BLOCK_TYPE));

        // NVSE once had `export`.
        assert_eq!(stmt_errors("int export = 1; export += 1;"), [""; 0]);
        assert_eq!(item_errors("export int x;"), [NO_ITEM]);
    }

    #[test]
    fn declarations_have_an_initializer_for_each_name() {
        assert_eq!(stmt_errors("int a = 1, b = 2; int c, d = 3, e;"), [""; 0]);
        assert_eq!(stmt_errors("int a, ;"), ["expected an identifier"]);
        assert_eq!(item_errors("int a, b;"), [""; 0]);
        // A variable of the script, a parameter and a loop variable have
        // none.
        assert_eq!(
            item_errors("int a = 1, b, c = 2;"),
            ["a variable of the script can't have an initializer"; 2]
        );
        assert_eq!(item_errors("fn (int a = 1, int b) {}"), [
            "a parameter can't have a default value"
        ]);
        assert_eq!(stmt_errors("for ([int k = 1, int v] in a) {}"), ["a variable of a 'for ... \
                                                                      in' can't have an \
                                                                      initializer"]);
    }

    #[test]
    fn blocks_have_a_parameter_after_two_colons() {
        let items = "MenuMode::1012 {} OnHitWith::SomeWeapon {} menumode {} Function {} Unused2 {}";
        assert_eq!(item_errors(items), [""; 0]);
        assert_eq!(item_errors("MenuMode:1012 {}"), [
            "expected '::' before the parameter of a block"
        ]);
        assert_eq!(item_errors("MenuMode 1012 {}"), ["expected '{'", NO_ITEM]);
        // A number or a name, and no other expression.
        assert_eq!(item_errors("MenuMode::(1012) {}")[0], "expected a number or a name");
        assert_eq!(item_errors("OnHitWith::\"a\" {}")[0], "expected a number or a name");
        assert_eq!(item_errors("MenuMode:: {}"), ["expected a number or a name"]);
    }

    #[test]
    fn blocks_have_the_parameter_of_their_type() {
        assert_eq!(item_errors("GameMode::1 {}"), ["'GameMode' takes no parameter"]);
        assert_eq!(item_errors("onload::player {}"), ["'onload' takes no parameter"]);
        assert_eq!(item_errors("MenuMode::player {}"), ["expected a number"]);
        assert_eq!(item_errors("MenuMode::1.5 {}"), ["expected a whole number"]);
        assert_eq!(item_errors("OnActivate::1 {}"), ["expected a name"]);
        assert_eq!(item_errors("OnActorEquip {}"), ["'OnActorEquip' needs a parameter"]);
        assert_eq!(item_errors("OnActorEquip::SomeItem {} OnActivate {}"), [""; 0]);

        assert_eq!(covered("name a; GameMode::1 {}"), ["1"]);
        assert_eq!(covered("name a; OnPackageDone {}"), ["OnPackageDone"]);
    }

    #[test]
    fn match_arms_are_values_bindings_and_a_default() {
        let arms = "1 -> {} -1 -> {} \"a\" -> {} y -> {} (y + 1) -> {} [1, 2] -> {} n: n > 3 -> \
                    {} _ -> {}";
        assert_eq!(stmt_errors(&format!("match (x) {{ {arms} }}")), [""; 0]);

        // A name is all of a value.
        let rest = "expected '->': a value that starts with a name goes in parentheses";
        assert_eq!(stmt_errors("match (x) { y + 1 -> {} 2 -> {} }"), [rest]);
        assert_eq!(stmt_errors("match (x) { f(y) -> {} y.z -> {} }"), [rest, rest]);
        assert_eq!(covered("name a; fn () { match (x) { y + 1 -> {} } }"), ["+"]);

        assert_eq!(stmt_errors("match (x) { int n -> {} }"), ["expected expression"]);
        assert_eq!(stmt_errors("match (x) { _ -> {} 1 -> {} _ -> {} }"), [
            "a match has one default arm"
        ]);
        assert_eq!(stmt_errors("match (x) {}"), ["expected a match arm"]);
        assert_eq!(stmt_errors("match (x) { 1 -> {}, 2 -> {} }"), ["expected expression"]);
        assert_eq!(stmt_errors("match (x) { 1 -> x = 2; }")[0], "expected '{'");
        assert_eq!(stmt_errors("match (x) { 1 {} 2 -> {} }"), ["expected '->'"]);
        assert_eq!(stmt_errors("match (x) { 1 2 -> {} }"), ["expected '->'"]);
    }

    #[test]
    fn literals_have_a_comma_between_two_items() {
        assert_eq!(
            stmt_errors("x = [1, 2, 3]; y = {1::2, 3::4}; z = []; z = a in [1, 2];"),
            [""; 0]
        );
        assert_eq!(stmt_errors("x = [1 2 3];"), ["expected ','"; 2]);
        assert_eq!(stmt_errors("x = {1::2 3::4};"), ["expected ','"]);
        assert_eq!(covered("name a; fn () { x = [1   2]; }"), [" "]);

        // And none after the last one, which a call and a function take.
        let after = "expected an item after ','";
        assert_eq!(stmt_errors("x = [1, 2,]; y = {1::2,}; z = a in [1,];"), [after; 3]);
        assert_eq!(stmt_errors("foo(1, 2,); fn f(int a, int b,) {};"), [""; 0]);
        assert_eq!(stmt_errors("foo(a b);"), ["expected ','"]);

        assert_eq!(stmt_errors("x = {1, 2};"), ["expected '::'"; 2]);
    }

    #[test]
    fn operators_before_an_operand_are_the_ones_of_nvse() {
        assert_eq!(
            stmt_errors("a = -b; a = !b; a = ~b; s = $b; a = #s; c = &b; a = *c; a = - -b;"),
            [""; 0]
        );
        assert_eq!(stmt_errors("++x; --x;"), [
            "'++' goes after its operand",
            "'--' goes after its operand"
        ]);
        assert_eq!(stmt_errors("y = +x;"), ["there is no unary '+'"]);
        assert_eq!(stmt_errors("x++; x--; a.b++; y = x++ + 1;"), [""; 0]);
    }

    #[test]
    fn an_operand_goes_on_as_far_as_nvse_lets_it() {
        assert_eq!(stmt_errors("a.b(c)[0][1]; f(1).g.h(2); (a[0]).b; (f)[0];"), [""; 0]);

        let call = "only a name can be called";
        assert_eq!(stmt_errors("f()(); a[0](1); (f)(1);"), [call; 3]);
        let dot = "a '.' follows a name, a call or parentheses";
        assert_eq!(stmt_errors("a[0].b; \"s\".b; [1].b;"), [dot; 3]);
        assert_eq!(stmt_errors("a[0]++; f()--; (x)++;"), [
            "'++' needs a variable before it",
            "'--' needs a variable before it",
            "'++' needs a variable before it"
        ]);
        // Nothing follows one of them.
        assert!(!stmt_errors("x++ ++;").is_empty());
        assert!(!stmt_errors("x++.y;").is_empty());

        assert_eq!(covered("name a; fn () { f()  (); }"), ["("]);
    }

    #[test]
    fn assignments_are_to_a_variable_a_field_or_an_element() {
        assert_eq!(stmt_errors("a = 1; a.b += 1; a[0] -= 1; a.b[c] = d = 2;"), [""; 0]);
        let target = "invalid assignment target";
        assert_eq!(stmt_errors("1 = x; (a) = 1; f() += 1; a + b = c; a = b + c = d;"), [target; 5]);
        assert_eq!(covered("name a; fn () { f()   += 1; }"), ["+="]);
        // An expression that is missing isn't a target to object to.
        assert_eq!(stmt_errors("= 1;"), ["expected expression"]);
    }

    #[test]
    fn a_for_declares_its_variable_and_has_a_condition() {
        let stmts = "for (int i = 0; i < 3; i++) {} for (int i; i < 3; i++) {} for (int v in a) \
                     {} for ([int k, _] in a) {} for ([_, int v] in a) {} for ([int v] in a) {}";
        assert_eq!(stmt_errors(stmts), [""; 0]);

        let declare = "a 'for' has to declare its variable";
        let condition = "a 'for' needs a condition";
        assert_eq!(stmt_errors("for (i = 0; i < 3; i++) {}"), [declare]);
        assert_eq!(stmt_errors("for (; i < 3; i++) {}"), [declare]);
        assert_eq!(stmt_errors("for (int i = 0;; i++) {}"), [condition]);
        assert_eq!(stmt_errors("for (;;) {}"), [declare, condition]);
        assert_eq!(stmt_errors("for (int i = 0, j = 1; i < 3; i++) {}"), [
            "a 'for' declares one variable"
        ]);
        assert_eq!(covered("name a; fn () { for (i = 0; i < 3; i++) {} }"), ["i"]);
    }

    #[test]
    fn a_for_in_has_a_variable_or_a_key_and_a_value() {
        assert_eq!(stmt_errors("for ([int k, int v, int w] in a) {}"), [
            "a pattern has a key and a value at most"
        ]);
        assert_eq!(stmt_errors("for ([[int k], int v] in a) {}"), [
            "a pattern can't hold another one"
        ]);
        assert_eq!(stmt_errors("for ([int k,] in a) {}"), ["expected a type"]);
        assert_eq!(stmt_errors("for (v in a) {}"), ["expected a type"]);
        assert_eq!(stmt_errors("for ([k, int v] in a) {}"), ["expected a type"]);
    }

    #[test]
    fn strings_end_on_their_line() {
        let quote = ["expected '\"'", "expected ';'"];
        assert_eq!(stmt_errors("x = \"abc;\n y = 1;"), quote);
        // The quote of the next line is of another string.
        assert_eq!(stmt_errors("x = \"abc\n\"def\";"), quote);
        // An interpolation over lines has more errors than this one, which
        // is the first of them.
        assert_eq!(stmt_errors("x = \"a${b +\n c}d\";")[0], "a string can't span lines");
        assert_eq!(stmt_errors(r#"x = "a\tb\\c\n\"";"#), [
            r#"invalid escape sequence, there are only \\, \n and \""#
        ]);
        assert_eq!(covered(r#"name a; fn () { x = "a\tb"; }"#), [r"\t"]);
    }

    #[test]
    fn what_is_open_in_a_string_ends_on_its_line() {
        // The errors of an interpolation that is still being typed.
        let open = ["a string can't span lines", "expected '}'", "expected '\"'", "expected ';'"];

        // The code after it is what it was without it: the `}` of the next
        // line closes the block, and the `else` is one.
        let text = "name a; fn () { if (a) { x = \"v: ${b\n } else { y = 1; } }";
        let (script, diagnostics) = parse_str(text);
        assert_eq!(diagnostics.len(), open.len(), "{diagnostics:?}");
        let kinds = script.syntax().leaves().map(|x| x.kind).collect::<Vec<_>>();
        assert!(kinds.contains(&TokenKind::ELSE_KW));
        let condition = find(script.syntax(), NodeKind::IF_STMT).expect("no `if`");
        assert_eq!(condition.end() as usize, text.len() - 2);

        assert_eq!(stmt_errors("x = \"v: ${b\n"), open);
        // An expression in it doesn't go on with the next line either.
        let errors = stmt_errors("x = \"v: ${b +\n foo();");
        assert!(errors.iter().any(|x| x == "expected expression"), "{errors:?}");
        assert_eq!(errors.len(), 1 + open.len(), "{errors:?}");
        // Nor does what is open in the expression: the next line has its
        // own errors, and no other ones.
        let nested = "x = \"${ f(\"a${ [b\n";
        let errors = stmt_errors(&format!("{nested} foo(1);"));
        assert!(!errors.iter().any(|x| x == "expected ','"), "{errors:?}");
        let more = stmt_errors(&format!("{nested} foo(1 2);"));
        assert_eq!(more.len(), errors.len() + 1, "{more:?}");
        assert!(more.iter().any(|x| x == "expected ','"), "{more:?}");
    }

    #[test]
    fn an_interpolation_has_no_brace() {
        let brace = "an interpolation can't have a '{', it ends at the next '}'";
        assert_eq!(stmt_errors("x = \"a${ {1::2}[1] }b\";"), [brace]);
        assert_eq!(stmt_errors("x = \"${ call(fn () { return 1; }) }\";"), [brace]);
        assert_eq!(covered("name a; fn () { x = \"${ {1::2}[1] }\"; }"), ["{"]);
        // A string in an interpolation has its own text and interpolations.
        assert_eq!(stmt_errors("x = \"a${ f(\"{\") }b{c}\" + \"${ \"${y}\" }}\";"), [""; 0]);
    }

    /// What each warning of a script covers. They are all that the script
    /// has, and each is of a crash of the compiler.
    fn script_crashes(text: &str) -> Vec<String> {
        let cover = |x: Diagnostic| {
            assert_eq!(x.severity, DiagnosticSeverity::Warning, "{}", x.msg);
            assert!(x.msg.starts_with("xNVSE's compiler crashes on "), "{}", x.msg);
            text.chars().skip(x.offset as usize).take(x.len as usize).collect()
        };
        parse_str(text).1.into_iter().map(cover).collect()
    }

    /// [`script_crashes`] of the statements of a function.
    fn crashes(stmts: &str) -> Vec<String> {
        script_crashes(&format!("name a; fn () {{ {stmts} }}"))
    }

    #[test]
    fn what_the_compiler_crashes_on_is_a_warning() {
        assert_eq!(crashes("for (int i = 0; i < 3;) {}"), ["for"]);
        assert_eq!(crashes("for (int i = 0; i < 3; i++) {} for (int v in a) {}"), [""; 0]);

        assert_eq!(crashes("match (x) { _ -> {} }"), ["match"]);
        assert_eq!(crashes("match (x) { 1 -> {} _ -> {} } match (y) { 1 -> {} }"), [""; 0]);

        assert_eq!(crashes("ShowMessage(msg, x); showmessage(msg, y, z, 5);"), ["x", "y"]);
        // It is a call like any other where it doesn't start a statement.
        let stmts = "ShowMessage(msg); ShowMessage(msg, 5); (ShowMessage(msg, x)); r = \
                     ShowMessage(msg, x); return ShowMessage(msg, x);";
        assert_eq!(crashes(stmts), [""; 0]);

        assert_eq!(crashes("x = 0b; x = 0bF0 + 0x; x = 3b;"), ["0b", "0bF0", "0x", "3b"]);
        assert_eq!(crashes("x = 0b1 + 0x1 + 0b01;"), [""; 0]);

        assert_eq!(crashes("b = x in []; b = x not in [ ];"), ["[]", "[ ]"]);
        // A list in parentheses is an array, which nothing is in when it is
        // empty.
        assert_eq!(crashes("b = x in ([]); b = x in [1]; b = x == [];"), [""; 0]);
    }

    #[test]
    fn a_block_that_is_no_function_returns_no_value() {
        let in_block = |stmts: &str| script_crashes(&format!("name a; GameMode {{ {stmts} }}"));
        assert_eq!(in_block("return 1;"), ["1"]);
        assert_eq!(in_block("if (x) { return x + 1; } while (x) { return (\"a\"); }"), [
            "x + 1", "(\"a\")"
        ]);
        assert_eq!(in_block("return; if (x) { return; }"), [""; 0]);
        // A function in the block returns for itself.
        let stmts = "ref f = fn () { return 1; }; fn g() { return 2; }; call(fn () { return 3; });";
        assert_eq!(in_block(stmts), [""; 0]);
        assert_eq!(in_block("ref f = fn () { return 1; }; return f();"), ["f()"]);
        // And the function of a script is one.
        assert_eq!(crashes("return 1; if (x) { return 2; }"), [""; 0]);

        let said = parse_str("name a; MenuMode::1 { return 1; }").1;
        assert_eq!(
            said[0].msg,
            "xNVSE's compiler crashes on a 'return' with a value outside of a function: \
             'MenuMode' has none to return, and 'return;' leaves it"
        );
    }

    #[test]
    fn a_binary_number_has_its_prefix_in_lower_case() {
        let warnings = |stmts: &str| {
            let (_, diagnostics) = parse_str(&format!("name a; fn () {{ {stmts} }}"));
            diagnostics.into_iter().map(|x| (x.severity, x.msg)).collect::<Vec<_>>()
        };

        let msg = "'0B101' is the number 0: a binary number starts with '0b', in lower case";
        assert_eq!(warnings("x = 0B101;"), [(DiagnosticSeverity::Warning, msg.into())]);
        assert_eq!(warnings("x = 0b101 + 0x0B1 + 0xAbC + 007 + 1.5;"), []);
    }

    #[test]
    fn a_number_is_as_far_as_the_compiler_reads_it() {
        let read = |stmts: &str| {
            let (_, diagnostics) = parse_str(&format!("name a; fn () {{ {stmts} }}"));
            let said = diagnostics.into_iter().map(|x| {
                assert_eq!(x.severity, DiagnosticSeverity::Warning, "{}", x.msg);
                let rest = ": the compiler reads no more of it";
                x.msg.strip_suffix(rest).unwrap_or_else(|| panic!("{}", x.msg)).to_string()
            });
            said.collect::<Vec<_>>()
        };

        // The hex digits that a number of any base takes are no part of a
        // decimal one, and an exponent has no sign.
        assert_eq!(read("x = 2ab;"), ["'2ab' is the number 2"]);
        assert_eq!(read("x = 1e-5 + 12e;"), ["'1e' is the number 1", "'12e' is the number 12"]);
        assert_eq!(read("x = 1.5e;"), ["'1.5e' is the number 1.5"]);
        // A binary number is its own digits after the `b`, whatever else it
        // has, and `x` is for hex after a 0.
        assert_eq!(read("x = 0b1a + 3b1;"), ["'0b1a' is the number 1", "'3b1' is the number 1"]);
        assert_eq!(read("x = 1x5 + 0B1F;"), ["'1x5' is the number 1", "'0B1F' is the number 0"]);

        // An exponent is one with digits, and an `f` says what a number is
        // anyway.
        assert_eq!(read("x = 1e5 + 1.5e3 + 1.5f + 2F + 0x1e;"), [""; 0]);
    }

    #[test]
    fn the_compiler_rejects_before_it_crashes() {
        // Each of these is an error, and nothing else.
        for stmts in [
            "for (i = 0; i < 3;) {}",
            "for (int i = 0;;) {}",
            "for (int i = 0; i < 3;",
            "match (x) { _ -> {} _ -> {} }",
            "match (x) { _ -> {",
            "ShowMessage(\"text\", x);",
            "ShowMessage(msg, 1.5, x);",
            // An error doesn't have to leave a node of its own.
            "for (int i = 0, j = 0; i < 3;) {}",
            "for (int i = 0; i < 3;) { x = ; }",
            "match x { _ -> {} }",
            "match (x) { _ -> { x = \"a\\q\"; } }",
            "ShowMessage(msg x);",
            "ShowMessage(msg, x)",
            "b = x in [;",
        ] {
            let (_, diagnostics) = parse_str(&format!("name a; fn () {{ {stmts} }}"));
            assert!(!diagnostics.is_empty(), "{stmts}");
            let is_error = |x: &Diagnostic| x.severity == DiagnosticSeverity::Error;
            assert!(diagnostics.iter().all(is_error), "{stmts}: {diagnostics:?}");
        }
    }

    #[test]
    fn a_show_message_statement_has_its_own_arguments() {
        let stmts = "ShowMessage(msg); ShowMessage(msg, 5); ShowMessage(msg, 0x10); \
                     showmessage(msg, null);";
        assert_eq!(stmt_errors(stmts), [""; 0]);

        let message = "expected the name of a message";
        let stmts = "ShowMessage(); ShowMessage(\"text\"); ShowMessage(5);";
        assert_eq!(stmt_errors(stmts), [message; 3]);
        assert_eq!(stmt_errors("ShowMessage(msg, 5.5);"), [
            "the duration of a message is a whole number"
        ]);
        assert_eq!(
            stmt_errors("ShowMessage(msg, 5, x); ShowMessage(msg, 5, 6);"),
            ["the duration of a message is its last argument"; 2]
        );
        let stmts = "ShowMessage(msg, 1 + 2); ShowMessage(msg, -5); ShowMessage(msg, \"a\"); \
                     ShowMessage(msg, true);";
        assert_eq!(stmt_errors(stmts), ["expected a name or a whole number"; 4]);
        assert_eq!(
            stmt_errors("ShowMessage(msg,); ShowMessage(msg, 5,);"),
            ["expected an argument after ','"; 2]
        );
        assert_eq!(covered("name a; fn () { ShowMessage(msg, 1 + 2); }"), ["1 + 2"]);
        // What doesn't parse has the error of the parser, and no other.
        assert_eq!(stmt_errors("ShowMessage(msg, 5; x = 1;"), ["expected ')'"]);

        // Nothing else starts a statement with its name.
        let call = "a statement that starts with 'ShowMessage' is a call of it, and nothing else";
        let stmts = "ShowMessage = 2; ShowMessage; ShowMessage(msg) + 1; ShowMessage(msg).x;";
        assert_eq!(stmt_errors(stmts), [call; 4]);
        // And anything else can have it.
        let stmts = "int ShowMessage = 1; x = ShowMessage; (ShowMessage(1 + 2, \"a\",)); \
                     player.ShowMessage(1.5);";
        assert_eq!(stmt_errors(stmts), [""; 0]);
    }

    #[test]
    fn block_comments_are_errors_and_comments() {
        let text = "name a; /* 1 */ fn () { x = /* 2\n */ 1; }";
        assert_eq!(
            messages(text),
            ["parsing error: block comments are not supported, use '//'"; 2]
        );
        assert_eq!(covered(text), ["/*", "/*"]);

        let (script, _) = parse_str(text);
        assert!(find(script.syntax(), NodeKind::ERROR).is_none());
    }

    #[test]
    fn an_error_leaves_what_closes_the_rule_around_it() {
        // The review's case: nothing after it is lost.
        let (script, _) = parse_str("name a; fn () { if (c) { int x = } y = 1; } fn () {}");
        let kinds = [NodeKind::IF_STMT, NodeKind::VAR_DECL_STMT, NodeKind::EXPR_STMT];
        assert!(kinds.iter().all(|x| find(script.syntax(), *x).is_some()));
        assert_eq!(stmt_errors("if (c) { int x = } y = 1;"), [
            "expected expression",
            "expected ';'"
        ]);

        assert_eq!(stmt_errors("foo(1, , 2); bar();"), ["expected expression"]);
        assert_eq!(stmt_errors("x = (1 + ); bar();"), ["expected expression"]);
        assert_eq!(stmt_errors("x = [1, ]; bar();"), ["expected an item after ','"]);
        assert_eq!(stmt_errors("int ; bar();"), ["expected an identifier"]);
        assert_eq!(stmt_errors("x = a. ; bar();"), ["expected an identifier"]);
        // The next statement is one.
        assert_eq!(stmt_errors("x = \n if (c) {} bar();"), ["expected expression", "expected ';'"]);
        assert_eq!(stmt_errors("int \n while (c) {} bar();"), [
            "expected an identifier",
            "expected ';'"
        ]);
    }

    #[test]
    fn a_token_that_nothing_waits_for_is_skipped() {
        assert_eq!(stmt_errors("x = ]; bar();"), ["expected expression"]);
        assert_eq!(stmt_errors("x = ); bar();"), ["expected expression"]);
        assert_eq!(stmt_errors("foo(]); bar();"), ["expected expression"]);
        assert_eq!(stmt_errors("int 5; bar();"), ["expected an identifier"]);
        assert_eq!(stmt_errors(") bar();"), ["expected expression"]);
    }

    #[test]
    fn a_declaration_without_its_type_keeps_its_name() {
        assert_eq!(item_errors("fn (a, int b) {}"), ["expected a type"]);
        assert_eq!(covered("name a; fn (a, int b) {}"), ["a"]);
        let (script, _) = parse_str("name a; fn (a, int b) {}");
        let params = find(script.syntax(), NodeKind::PARAM_LIST).expect("no parameters");
        let names = params.children.iter().filter_map(|x| x.node());
        assert_eq!(names.filter(|x| find(x, NodeKind::NAME).is_some()).count(), 2);

        // What is no type and no name is one error, and one token.
        assert_eq!(item_errors("fn (5, int b) {}"), ["expected a type"]);
    }

    #[test]
    fn a_block_without_its_brace_has_no_statements() {
        assert_eq!(stmt_errors("if (a) a = 2; b = 3;"), ["expected '{'"]);
        assert_eq!(stmt_errors("while (a)\n b = 3;"), ["expected '{'"]);
    }

    #[test]
    fn what_is_no_item_is_one_error() {
        assert_eq!(item_errors("some garbage here; fn () {}"), [NO_ITEM]);
        // With the block that it has.
        assert_eq!(item_errors("garbage { int x; fn () {} } fn () {}"), [NO_ITEM]);
        assert_eq!(item_errors("fn () {} } fn () {}"), [NO_ITEM]);
    }

    #[test]
    fn rules_look_past_the_end_of_the_file() {
        // `for` looks two tokens ahead for an `in`.
        let (_, diagnostics) = parse_str("name a; fn () { for (int");
        assert!(!diagnostics.is_empty());
    }

    #[test]
    fn an_interpolation_ends_at_its_brace() {
        for string in ["\"${a b}\"", "\"${a b + \"c\"} d\"", "\"${a b} ${c}\""] {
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
    fn an_interpolation_without_its_expression_ends_at_its_brace() {
        use NodeKind::{EXPR_STMT, IF_STMT};

        // The review's cases: the next `}` is the one of a block, and no `;`
        // comes before it.
        let cases: [(&str, &[&str], &[NodeKind]); 6] = [
            (r#"if (c) { Print("${}") } y = 1;"#, &["expected expression", "expected ';'"], &[
                IF_STMT, EXPR_STMT,
            ]),
            (
                r#"if (c) { Print("${a.}") } y = 1;"#,
                &["expected an identifier", "expected ';'"],
                &[IF_STMT, EXPR_STMT],
            ),
            (r#"if (c) { Print("${a +}") } y = 1;"#, &["expected expression", "expected ';'"], &[
                IF_STMT, EXPR_STMT,
            ]),
            (
                r#"if (c) { Print("${f(}") } y = 1;"#,
                &["expected expression", "expected ')'", "expected ';'"],
                &[IF_STMT, EXPR_STMT],
            ),
            (r#"x = {"${}" :: 1}; y = 1;"#, &["expected expression"], &[EXPR_STMT, EXPR_STMT]),
            (r#"if (s == "${}") { y = 1; }"#, &["expected expression"], &[IF_STMT]),
        ];
        for (stmts, errors, kinds) in cases {
            assert_eq!(stmt_errors(stmts), errors, "{stmts}");

            // The block of the function has its statements and its `}`.
            let text = format!("name a; fn () {{ {stmts} }}");
            let (script, _) = parse_str(&text);
            let block = find(script.syntax(), NodeKind::BLOCK_STMT).expect("no block");
            let stmt_kinds = block.children.iter().filter_map(|x| x.node()).map(|x| x.kind);
            assert_eq!(stmt_kinds.collect::<Vec<_>>(), kinds, "{stmts}");
            let end = block.last_token().map(|x| (x.kind, x.end() as usize));
            assert_eq!(end, Some((TokenKind::RBRACK, text.len())), "{stmts}");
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
