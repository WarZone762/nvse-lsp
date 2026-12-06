use std::sync::Arc;

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::DiagnosticSeverity;

use crate::{
    ast::{self, AstNode},
    lexer::Lexer,
    parser::{DiagnosticAt, Event, parse},
    syntax_node::{Node, NodeKind, NodeOrToken, Token, TokenKind},
};

pub fn generate_ast(text: &str) -> String {
    let mut tree = parse_str(text).0.syntax().tree_string(text);
    tree.push('\n');
    tree
}

pub fn parse_str(string: &str) -> (ast::Script, Vec<Diagnostic>) {
    let tokens = Lexer::new(string).collect_vec();

    let (root, diagnostics) =
        output_to_tree(process_events(parse(tokens.iter().map(|x| x.kind).collect())), tokens);
    (AstNode::cast(root).expect("first node of a file is not a Script"), diagnostics)
}

pub fn output_to_tree(output: Vec<Event>, tokens: Vec<Token>) -> (Arc<Node>, Vec<Diagnostic>) {
    let builder = TriviaBuilder::new(tokens);
    builder.process(output)
}

pub fn process_events(mut events: Vec<Event>) -> Vec<Event> {
    let mut output = vec![];
    let mut forward_parents = vec![];

    for i in 0..events.len() {
        match events[i].take() {
            Event::Start(kind, forward_parent) => {
                forward_parents.push(kind);
                let mut idx = i;
                let mut fp = forward_parent;
                while let Some(fwd) = fp {
                    idx += fwd;
                    let Event::Start(kind, forward_parent) = events[idx].take() else {
                        unreachable!()
                    };
                    forward_parents.push(kind);
                    fp = forward_parent;
                }

                output.extend(forward_parents.drain(..).rev().filter_map(|x| match x {
                    NodeKind::TOMBSTONE => None,
                    x => Some(Event::Start(x, None)),
                }));
            }
            x => output.push(x),
        }
    }

    output
}

#[derive(Debug, Default)]
pub struct TreeBuilder {
    parents: Vec<(Node, usize)>,
    children: Vec<NodeOrToken>,
}

impl TreeBuilder {
    pub fn token(&mut self, token: Token) {
        self.children.push(Arc::new(token).into());
    }

    pub fn start_node(&mut self, kind: NodeKind) {
        let node = Node::new(
            kind,
            self.children
                .last()
                .map(|x| x.end())
                .or_else(|| Some(self.parents.last()?.0.end()))
                .unwrap_or(0),
        );
        self.parents.push((node, self.children.len()));
    }

    pub fn finish_node(&mut self) {
        let (node, first_child) = self
            .parents
            .pop()
            .expect("called TreeBuilder::finish_node more times than TreeBuilder::start_node");
        let mut node = Arc::new(node);
        let mut children = self.children.split_off(first_child);
        unsafe {
            for child in &mut children {
                *child.parent_mut() = Some(Arc::downgrade(&node));
            }
            Arc::get_mut_unchecked(&mut node).children = children;
        }
        self.children.push(node.into());
    }

    pub fn finish(mut self) -> Arc<Node> {
        let Some(root) = self.children.pop() else { panic!("TreeBuilder has no root node") };
        let NodeOrToken::Node(root) = root else { panic!("TreeBuilder root is a token") };
        root
    }
}

#[derive(Debug)]
pub struct TriviaBuilder {
    tokens: Vec<Token>,
    token_pos: usize,
    diagnostics: Vec<Diagnostic>,
    tree_builder: TreeBuilder,
}

impl TriviaBuilder {
    pub fn new(tokens: Vec<Token>) -> Self {
        Self { tokens, token_pos: 0, diagnostics: vec![], tree_builder: TreeBuilder::default() }
    }

    pub fn process(mut self, events: Vec<Event>) -> (Arc<Node>, Vec<Diagnostic>) {
        for e in events {
            match e {
                Event::Start(kind, _) => self.start_node(kind),
                Event::Diagnostic(msg, severity, at) => self.diagnostic(msg, severity, at),
                Event::Token(_) => self.token(),
                Event::Finish => self.finish_node(false),
            }
        }
        self.attach_trivia();

        self.finish()
    }

    fn token(&mut self) {
        self.attach_trivia();
        self.do_token();
    }

    fn start_node(&mut self, kind: NodeKind) {
        if !self.tree_builder.parents.is_empty() {
            self.attach_trivia();
        }
        self.tree_builder.start_node(kind);
    }

    fn finish_node(&mut self, is_last: bool) {
        if self.tree_builder.parents.len() > 1 || is_last {
            self.tree_builder.finish_node()
        }
    }

    fn diagnostic(&mut self, msg: String, severity: DiagnosticSeverity, at: DiagnosticAt) {
        let rest = self.tokens.get(self.token_pos..).unwrap_or_default();
        // The token that the parser is at comes after the trivia that isn't
        // in the tree yet. The end of the file has none, and a diagnostic for
        // it is where one for a gap is.
        let token = match at {
            DiagnosticAt::Token => {
                rest.iter().find(|x| !is_trivia(x.kind)).filter(|x| x.kind != TokenKind::EOF)
            }
            DiagnosticAt::Gap => None,
        };
        let (offset, len) = match token {
            Some(token) => (token.offset, token.len),
            None => (rest.first().or(self.tokens.last()).map_or(0, |x| x.offset), 1),
        };

        self.diagnostics.push(Diagnostic { msg, severity, offset, len });
    }

    fn attach_trivia(&mut self) {
        while self.token_pos < self.tokens.len() {
            if !is_trivia(self.tokens[self.token_pos].kind) {
                break;
            }
            self.do_token();
        }
    }

    fn do_token(&mut self) {
        self.tree_builder.token(self.tokens[self.token_pos].clone());
        self.token_pos += 1;
    }

    fn finish(mut self) -> (Arc<Node>, Vec<Diagnostic>) {
        self.finish_node(true);

        (self.tree_builder.finish(), self.diagnostics)
    }
}

fn is_trivia(kind: TokenKind) -> bool {
    matches!(kind, TokenKind::WHITESPACE | TokenKind::COMMENT)
}

#[derive(Debug)]
pub struct Diagnostic {
    pub msg: String,
    pub severity: DiagnosticSeverity,
    pub offset: u32,
    pub len: u32,
}
