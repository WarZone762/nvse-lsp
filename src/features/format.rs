use std::fmt;

use tower_lsp_server::gen_lsp_types::{
    DiagnosticSeverity, FormattingOptions, Position, Range, TextEdit,
};

use crate::{
    ast::AstNode,
    doc::Doc,
    lexer::{Lexer, line_ends},
    syntax_node::{Node, NodeKind, NodeOrToken, Token, TokenKind},
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FormatError {
    /// The tree of a file that doesn't parse doesn't say where its tokens
    /// belong.
    SyntaxErrors,
    /// The formatted text has other tokens than the file, which only a bug in
    /// the formatter explains.
    TokensChanged,
}

impl fmt::Display for FormatError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::SyntaxErrors => "the file has syntax errors",
            Self::TokensChanged => "formatting would change more than whitespace",
        })
    }
}

impl Doc<'_> {
    /// The edit that formats the file, which a formatted file has none of.
    pub fn format(&self, opts: &FormattingOptions) -> Result<Option<TextEdit>, FormatError> {
        if self.meta.diagnostics.iter().any(|x| x.severity == DiagnosticSeverity::Error) {
            return Err(FormatError::SyntaxErrors);
        }

        let formatted = Formatter::new(&self.text, opts).format(self.hir.node.syntax());
        if !same_tokens(&self.text, &formatted) {
            return Err(FormatError::TokensChanged);
        }
        if formatted == *self.text {
            return Ok(None);
        }

        // The edit replaces the whole text, so its end has to be exact: a
        // client would keep what a shorter range leaves.
        let range = Range::new(Position::new(0, 0), self.lines.end());

        Ok(Some(TextEdit { range, new_text: formatted }))
    }
}

/// Whether two texts have the same tokens, whatever separates them.
fn same_tokens(a: &str, b: &str) -> bool {
    fn tokens(text: &str) -> impl Iterator<Item = (TokenKind, &str)> {
        Lexer::new(text)
            .filter(|x| x.kind != TokenKind::WHITESPACE)
            .map(move |x| (x.kind, written(x.kind, x.text(text))))
    }

    tokens(a).eq(tokens(b))
}

/// The text of a token as the formatter writes it, which is all of it apart
/// from the whitespace that ends a comment.
fn written(kind: TokenKind, text: &str) -> &str {
    if kind == TokenKind::COMMENT { text.trim_end() } else { text }
}

/// What ends the lines of a text, which is what ends the lines of the
/// formatted one. A text that has more than one kind goes by `\r\n` first,
/// and one without a line end gets a `\n`.
fn eol(text: &str) -> &'static str {
    if text.contains("\r\n") {
        "\r\n"
    } else if text.contains('\n') || !text.contains('\r') {
        "\n"
    } else {
        "\r"
    }
}

/// Whether two tokens read as other tokens with nothing between them, like
/// the two `-` of `- -x`.
fn fuses(a: &str, b: &str) -> bool {
    let joined = format!("{a}{b}");
    let mut tokens = Lexer::new(&joined).map(|x| x.text(&joined)).filter(|x| !x.is_empty());
    !(tokens.next() == Some(a) && tokens.next() == Some(b) && tokens.next().is_none())
}

/// Writes every token of the tree as it is, and chooses only the whitespace
/// between them. A statement goes on one line, and a comment keeps the line
/// that it's on.
#[derive(Debug)]
struct Formatter<'a> {
    text: &'a str,
    indent_unit: String,
    eol: &'static str,
    out: String,

    /// How far the line that is being written is indented.
    line_indent: usize,
    /// How far the line is indented that each open block is indented from.
    blocks: Vec<usize>,
    /// How far the line is indented that a lambda starts on, when its block
    /// is what comes next.
    lambda_at: Option<usize>,
    /// How far the line is indented that each open bracket is on.
    brackets: Vec<usize>,
    /// The token that was written last.
    prev: Option<Tok<'a>>,
    /// The line breaks in the whitespace after `prev`.
    newlines: usize,
    /// Whether the next token starts an item, a statement or a match arm,
    /// each of which starts a line.
    line_start: bool,
    /// Whether a statement is under way, which a line break then continues.
    mid_stmt: bool,
}

#[derive(Debug, Clone, Copy)]
enum Gap {
    None,
    Space,
    Line { blank: bool, indent: usize },
}

impl<'a> Formatter<'a> {
    fn new(text: &'a str, opts: &FormattingOptions) -> Self {
        Self {
            text,
            indent_unit: if opts.insert_spaces {
                " ".repeat(opts.tab_size as usize)
            } else {
                "\t".into()
            },
            eol: eol(text),
            out: String::with_capacity(text.len()),
            line_indent: 0,
            blocks: vec![],
            lambda_at: None,
            brackets: vec![],
            prev: None,
            newlines: 0,
            line_start: false,
            mid_stmt: false,
        }
    }

    fn format(mut self, root: &Node) -> String {
        self.node(root);
        if self.prev.is_some() {
            self.out.push_str(self.eol);
        }
        self.out
    }

    /// How far a line is indented that starts a statement.
    fn indent(&self) -> usize {
        self.blocks.last().map_or(0, |x| x + 1)
    }

    /// How far the line is indented that a block which opens here is indented
    /// from. That is the line its statement starts on, or its lambda, which
    /// can start on a line that continues a statement.
    fn block_base(&self) -> usize {
        self.lambda_at.unwrap_or_else(|| self.indent())
    }

    fn node(&mut self, node: &Node) {
        let is_lambda = node.kind == NodeKind::LAMBDA_EXPR;
        let mut starts_at = self.line_indent;
        for (i, child) in node.children.iter().enumerate() {
            match child {
                NodeOrToken::Token(x) => {
                    self.token(x, node.kind, i == 0);
                    if i == 0 {
                        starts_at = self.line_indent;
                    }
                }
                NodeOrToken::Node(x) => {
                    let own_line = starts_line(node.kind, x.kind);
                    self.line_start |= own_line;
                    if is_lambda && x.kind == NodeKind::BLOCK_STMT {
                        self.lambda_at = Some(starts_at);
                    }
                    self.node(x);
                    if own_line {
                        self.mid_stmt = false;
                    }
                }
            }
        }
    }

    fn token(&mut self, token: &Token, parent: NodeKind, first: bool) {
        let text = token.text(self.text);
        if token.kind == TokenKind::WHITESPACE {
            self.newlines += line_ends(text);
            return;
        }

        let cur = Tok { kind: token.kind, parent, first, text: written(token.kind, text) };
        match self.gap(&cur) {
            Gap::None => (),
            Gap::Space => self.out.push(' '),
            Gap::Line { blank, indent } => {
                self.out.push_str(self.eol);
                if blank {
                    self.out.push_str(self.eol);
                }
                for _ in 0..indent {
                    self.out.push_str(&self.indent_unit);
                }
                self.line_indent = indent;
            }
        }
        self.out.push_str(cur.text);

        if cur.kind != TokenKind::COMMENT {
            self.line_start = false;
            // What follows a `{` or the script's name is a new statement.
            self.mid_stmt = !(cur.opens_block() || cur.ends_script_name());
        }
        if cur.opens_block() {
            self.blocks.push(self.block_base());
            self.lambda_at = None;
        } else if cur.closes_block() {
            let base = self.blocks.pop().unwrap_or(0);
            // What follows a block is a new statement or the rest of this
            // one. Neither is indented more than the `}`, which is on a line
            // that continues a statement when the block's lambda starts on
            // one.
            self.mid_stmt = base > self.indent();
        } else if cur.opens_bracket() {
            self.brackets.push(self.line_indent);
        } else if cur.closes_bracket() {
            self.brackets.pop();
        }
        self.prev = Some(cur);
        self.newlines = 0;
    }

    fn gap(&self, cur: &Tok<'_>) -> Gap {
        let Some(prev) = &self.prev else { return Gap::None };
        // A comment is all of the line after its `//`.
        let after_comment = prev.kind == TokenKind::COMMENT;

        // What closes a block starts its line under the line that the block
        // is indented from, and a bracket under the line that its pair is on.
        // Neither has a blank line before it.
        let closing =
            |open: &[usize]| Gap::Line { blank: false, indent: open.last().copied().unwrap_or(0) };

        if cur.closes_block() {
            return if prev.opens_block() { Gap::None } else { closing(&self.blocks) };
        }

        let blank = self.newlines > 1 && !prev.opens_block();
        let continued = |mid_stmt: bool| self.indent() + usize::from(mid_stmt);

        if cur.kind == TokenKind::COMMENT {
            if self.newlines > 0 || after_comment {
                Gap::Line { blank, indent: continued(self.mid_stmt) }
            } else {
                Gap::Space
            }
        } else if self.line_start {
            Gap::Line { blank, indent: self.indent() }
        } else if after_comment {
            if cur.closes_bracket() {
                closing(&self.brackets)
            } else if cur.opens_block() {
                Gap::Line { blank, indent: self.block_base() }
            } else {
                Gap::Line { blank, indent: continued(self.mid_stmt) }
            }
        } else if glued(prev, cur) {
            Gap::None
        } else {
            Gap::Space
        }
    }
}

/// Whether a child of a node starts a line of its own.
fn starts_line(parent: NodeKind, child: NodeKind) -> bool {
    match parent {
        NodeKind::SCRIPT => child != NodeKind::NAME,
        NodeKind::BLOCK_STMT => true,
        NodeKind::MATCH_STMT => child == NodeKind::MATCH_ARM,
        _ => false,
    }
}

/// Whether nothing separates two tokens of a line. A space does unless
/// something here says otherwise.
fn glued(a: &Tok<'_>, b: &Tok<'_>) -> bool {
    use NodeKind as N;
    use TokenKind::*;

    let tight = |x: &Tok<'_>| {
        matches!((x.kind, x.parent), (DOT, _) | (COLON_2, N::KV_PAIR | N::BLOCK_TYPE_ITEM))
    };

    a.opens_bracket()
        || b.glues_left()
        || tight(a)
        || tight(b)
        // Whitespace in a string is part of the string.
        || a.kind == STR_SHARD
        || b.kind == STR_SHARD
        || (a.kind == QUOTE_DOUBLE && a.first)
        || (b.kind == QUOTE_DOUBLE && !b.first)
        || (a.kind == RBRACK && a.parent == N::STR_SHARD_EXPR)
        || matches!(
            (b.kind, b.parent),
            (LPAREN, N::ARG_LIST | N::VERSION_DIRECTIVE)
                | (LSQ_BRACK, N::SUBSCRIPT_EXPR)
                | (_, N::POSTFIX_EXPR)
                // The name of a match arm, as in `n: n > 3 -> {}`.
                | (COLON, N::MATCH_ARM)
        )
        // `#version`
        || (a.kind == NUM_SIGN && a.parent == N::VERSION_DIRECTIVE)
        // `fn name()`, but `fn ()`.
        || (b.kind == LPAREN && b.parent == N::PARAM_LIST && a.kind != FN_KW)
        || (a.parent == N::UNARY_EXPR && !fuses(a.text, b.text))
        // `cond ?: other`
        || (a.kind == QUESTION_MARK && b.kind == COLON)
}

/// A token and where it is in the tree.
#[derive(Debug, Clone, Copy)]
struct Tok<'a> {
    kind: TokenKind,
    /// The kind of the node that the token is a child of.
    parent: NodeKind,
    /// Whether the token is the first child of that node.
    first: bool,
    text: &'a str,
}

impl Tok<'_> {
    /// Whether the token is a brace with lines of their own between it and
    /// its pair.
    fn is_block_brace(&self) -> bool {
        matches!(self.parent, NodeKind::BLOCK_STMT | NodeKind::MATCH_STMT)
    }

    fn opens_block(&self) -> bool {
        self.kind == TokenKind::LBRACK && self.is_block_brace()
    }

    fn closes_block(&self) -> bool {
        self.kind == TokenKind::RBRACK && self.is_block_brace()
    }

    fn ends_script_name(&self) -> bool {
        self.kind == TokenKind::SEMICOLON && self.parent == NodeKind::SCRIPT
    }

    /// Whether the token opens a pair of brackets that isn't a block's.
    /// Nothing separates it from what follows it.
    fn opens_bracket(&self) -> bool {
        match self.kind {
            TokenKind::LPAREN | TokenKind::LSQ_BRACK | TokenKind::DOLLAR_LBRACK => true,
            TokenKind::LBRACK => self.parent == NodeKind::LIT_MAP,
            _ => false,
        }
    }

    /// Whether the token closes what [`Self::opens_bracket`] opens.
    fn closes_bracket(&self) -> bool {
        match self.kind {
            TokenKind::RPAREN | TokenKind::RSQ_BRACK => true,
            TokenKind::RBRACK => {
                matches!(self.parent, NodeKind::LIT_MAP | NodeKind::STR_SHARD_EXPR)
            }
            _ => false,
        }
    }

    /// Whether nothing separates the token from what precedes it.
    fn glues_left(&self) -> bool {
        self.closes_bracket() || matches!(self.kind, TokenKind::COMMA | TokenKind::SEMICOLON)
    }
}

#[cfg(test)]
mod tests;
