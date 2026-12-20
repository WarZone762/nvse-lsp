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
mod tests;
