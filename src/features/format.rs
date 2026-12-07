use std::fmt;

use tower_lsp_server::gen_lsp_types::{
    DiagnosticSeverity, FormattingOptions, Position, Range, TextEdit,
};

use crate::{
    ast::AstNode,
    doc::Doc,
    lexer::Lexer,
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
            eol: if text.contains("\r\n") { "\r\n" } else { "\n" },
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
            self.newlines += text.matches('\n').count();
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
mod test {
    use tower_lsp_server::gen_lsp_types::{FormattingOptions, TextDocumentItem, Uri};

    use super::*;
    use crate::{db::Database, tree_builder::parse_str};

    fn try_format(text: &str) -> Result<String, FormatError> {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Uri::parse("file://test").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        });

        let opts = FormattingOptions { tab_size: 4, insert_spaces: true, ..Default::default() };
        let edit = db.doc(file_id).format(&opts)?;
        Ok(edit.map(|x| x.new_text).unwrap_or_else(|| text.into()))
    }

    fn format(text: &str) -> String {
        try_format(text).unwrap_or_else(|err| panic!("{err}:\n{text}"))
    }

    /// The formatted statements of a function's body.
    fn body(text: &str) -> String {
        let formatted = format(&format!("name a;\nfn () {{\n{text}\n}}\n"));
        let body = formatted
            .strip_prefix("name a;\nfn () {\n")
            .and_then(|x| x.strip_suffix("\n}\n"))
            .unwrap_or_else(|| panic!("no body:\n{formatted}"));
        body.lines().map(|x| x.strip_prefix("    ").unwrap_or(x)).collect::<Vec<_>>().join("\n")
    }

    /// The text with other whitespace between its tokens, which `seed`
    /// chooses.
    fn respaced(text: &str, seed: u64) -> String {
        let mut state = seed.wrapping_mul(0x9E37_79B9_7F4A_7C15) | 1;
        let mut random = move || {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            state as usize
        };

        let tokens = Lexer::new(text).collect::<Vec<_>>();
        let mut out = String::new();
        let mut prev = "";
        // Whether each string and brace that is open is a string.
        let mut open = vec![];
        for (i, token) in tokens.iter().enumerate() {
            if token.kind != TokenKind::WHITESPACE {
                match token.kind {
                    TokenKind::QUOTE_DOUBLE if open.last() == Some(&true) => drop(open.pop()),
                    TokenKind::QUOTE_DOUBLE => open.push(true),
                    TokenKind::LBRACK | TokenKind::DOLLAR_LBRACK => open.push(false),
                    TokenKind::RBRACK => drop(open.pop()),
                    _ => (),
                }
                prev = token.text(text);
                out.push_str(prev);
                continue;
            }

            let next = tokens.get(i + 1).map_or("", |x| x.text(text));
            let gaps: &[&str] = if prev.starts_with("//") {
                &["\n", "\n\n\n", " \n\t"]
            } else if open.contains(&true) {
                // An interpolation is on the line of its string.
                &[" ", "\t  "]
            } else if fuses(prev, next) {
                &[" ", "\t  ", "\n", "\n\n\n"]
            } else {
                &["", " ", "\t  ", "\n", "\n\n\n"]
            };
            out.push_str(gaps[random() % gaps.len()]);
        }
        out
    }

    test_each_file::test_each_file! { for ["gek"] in "./test_data" as fixtures => fixture }

    fn fixture([text]: [&str; 1]) {
        if !parse_str(text).1.is_empty() {
            assert_eq!(try_format(text), Err(FormatError::SyntaxErrors));
            return;
        }

        // The fixtures are close to formatted, so they also go through the
        // formatter with their lines broken anywhere.
        let texts = (0..4).map(|seed| respaced(text, seed));
        for text in [text.to_string()].into_iter().chain(texts) {
            let formatted = format(&text);
            assert!(same_tokens(&text, &formatted), "tokens changed:\n{formatted}");
            assert_eq!(parse_str(&formatted).1.len(), 0, "syntax errors:\n{formatted}");
            similar_asserts::assert_eq!(format(&formatted), formatted, "not idempotent");
        }
    }

    #[test]
    fn token_comparison_sees_what_whitespace_cannot_explain() {
        assert!(same_tokens("x = - -y; // c  \n", "x=- -y;// c\n\n"));
        assert!(!same_tokens("x = - -y;", "x = --y;"));
        assert!(!same_tokens("foo(a, // why\n b);", "foo(a, b);"));
        assert!(!same_tokens("int a, b;", "int a;"));
        assert!(!same_tokens("\"a b\"", "\"a  b\""));
    }

    #[test]
    fn every_declared_name_stays() {
        assert_eq!(body("int a,b ,c;"), "int a, b, c;");
        assert_eq!(body("int a, b=2;"), "int a, b = 2;");
        assert_eq!(body("int a=1,b=2 , c;"), "int a = 1, b = 2, c;");
    }

    #[test]
    fn block_types_keep_their_parameter() {
        assert_eq!(
            format("name a;\nMenuMode :: 1012 {\nfoo();\n}\nGameMode{}\nOnHit::  player{}\n"),
            "name a;\nMenuMode::1012 {\n    foo();\n}\nGameMode {}\nOnHit::player {}\n"
        );
    }

    #[test]
    fn versions_take_a_line() {
        assert_eq!(
            format("name a; # version ( \"nvse\" ,6,3 , 5 ) #version(\"JIP\",57) fn () {}\n"),
            "name a;\n#version(\"nvse\", 6, 3, 5)\n#version(\"JIP\", 57)\nfn () {}\n"
        );
        assert_eq!(
            format("name a;\n\n#version(\"nvse\", 6) // c\n// d\nint x;\n"),
            "name a;\n\n#version(\"nvse\", 6) // c\n// d\nint x;\n"
        );
    }

    #[test]
    fn for_headers_keep_their_parts_in_place() {
        assert_eq!(body("for (int i = 0;i < 10;i += 1) {}"), "for (int i = 0; i < 10; i += 1) {}");
        assert_eq!(body("for (int i ; i < 10;i++) {}"), "for (int i; i < 10; i++) {}");
        assert_eq!(body("for (int i = 0; i < 10;) {}"), "for (int i = 0; i < 10;) {}");
        assert_eq!(body("for(int x in arr){}"), "for (int x in arr) {}");
    }

    #[test]
    fn lambdas_keep_their_arrow() {
        assert_eq!(body("ref f = fn(int x)->x + 1;"), "ref f = fn (int x) -> x + 1;");
        assert_eq!(body("ref f = fn(){return 1;};"), "ref f = fn () {\n    return 1;\n};");
    }

    #[test]
    fn operators_made_of_words_stay_whole() {
        assert_eq!(body("x = a  not  in  b;"), "x = a not in b;");
        assert_eq!(body("x = a in [1,2];"), "x = a in [1, 2];");
    }

    #[test]
    fn wildcards_stay() {
        assert_eq!(
            body("match (x) {\n1 -> {}\n_ -> {\nfoo();\n}\n}"),
            "match (x) {\n    1 -> {}\n    _ -> {\n        foo();\n    }\n}"
        );
        assert_eq!(body("for ([_,int v] in arr) {}"), "for ([_, int v] in arr) {}");
        assert_eq!(body("for ([ _ , _ ] in arr) {}"), "for ([_, _] in arr) {}");
    }

    #[test]
    fn match_arms_keep_their_names() {
        assert_eq!(
            body("match (x) {\nn :n>3->{}\ny->{}\n( y+1 ) -> {}\n- 1 -> {}\n}"),
            "match (x) {\n    n: n > 3 -> {}\n    y -> {}\n    (y + 1) -> {}\n    -1 -> {}\n}"
        );
    }

    #[test]
    fn comments_between_list_elements_stay() {
        assert_eq!(body("x = [1, // two\n2];"), "x = [1, // two\n    2];");
        assert_eq!(
            format("name a;\nfn (int a, // p\nint b) {}\n"),
            "name a;\nfn (int a, // p\n    int b) {}\n"
        );
        assert_eq!(body("int a, // one\nb = 2;"), "int a, // one\n    b = 2;");
    }

    #[test]
    fn line_comments_end_their_line() {
        assert_eq!(body("if (x) {\n} // c1\nelse { // c2\n}"), "if (x) {} // c1\nelse { // c2\n}");
        assert_eq!(body("x = a + // c\nb;"), "x = a + // c\n    b;");
        assert_eq!(body("foo(a, // c\nb);\nbar();"), "foo(a, // c\n    b);\nbar();");
        assert_eq!(body("foo(a,\n// c\nb);"), "foo(a,\n    // c\n    b);");
        assert_eq!(body("foo( // c\na);"), "foo( // c\n    a);");
        assert_eq!(format("name a;\nfn () // c\n{\n}\n"), "name a;\nfn () // c\n{}\n");
    }

    #[test]
    fn closing_brackets_after_a_comment_go_under_the_line_that_opens_them() {
        assert_eq!(
            body("foo(a, // c\nb, // d\n);\nbar();"),
            "foo(a, // c\n    b, // d\n);\nbar();"
        );
        assert_eq!(body("x = [1, // c\n2 // d\n];"), "x = [1, // c\n    2 // d\n];");
        assert_eq!(
            body("x = {\"a\"::1, // c\n\"b\"::2 // d\n};"),
            "x = {\"a\"::1, // c\n    \"b\"::2 // d\n};"
        );
        assert_eq!(
            format("name a;\nfn (int a, // p\nint b // q\n) {}\n"),
            "name a;\nfn (int a, // p\n    int b // q\n) {}\n"
        );
        assert_eq!(body("if (x // c\n) {\nfoo();\n}"), "if (x // c\n) {\n    foo();\n}");
        assert_eq!(body("foo(a // c\n// d\n);"), "foo(a // c\n    // d\n);");
        assert_eq!(body("foo(a // c\n\n// d\n\n\n);"), "foo(a // c\n\n    // d\n);");
        assert_eq!(body("x = foo(a // c\n) + b[i // d\n];"), "x = foo(a // c\n) + b[i // d\n];");
        // The inner brackets open on a line that continues the statement.
        assert_eq!(
            body("foo(a, // c\nbar(b, // d\nc // e\n), // f\nd // g\n);"),
            "foo(a, // c\n    bar(b, // d\n    c // e\n    ), // f\n    d // g\n);"
        );
        assert_eq!(
            body("foo(a, fn () {\nbar(b // c\n);\n} // d\n);"),
            "foo(a, fn () {\n    bar(b // c\n    );\n} // d\n);"
        );
    }

    #[test]
    fn blocks_of_lambdas_are_indented_from_the_line_the_lambda_starts_on() {
        assert_eq!(
            body("foo(a, // c\nfn () {\nbar();\n} // d\n// e\n);"),
            "foo(a, // c\n    fn () {\n        bar();\n    } // d\n    // e\n);"
        );
        assert_eq!(
            body("foo(a, // c\nfn () {\nbar();\n}, // d\nb);"),
            "foo(a, // c\n    fn () {\n        bar();\n    }, // d\n    b);"
        );
        assert_eq!(
            body("x = a ? // c\nfn () {\nfoo();\n} // d\n: b;"),
            "x = a ? // c\n    fn () {\n        foo();\n    } // d\n    : b;"
        );
        assert_eq!(
            body("foo(a, // c\nfn () {\nmatch (x) {\n1 -> {\nbar(b // d\n);\n}\n}\n});"),
            concat!(
                "foo(a, // c\n",
                "    fn () {\n",
                "        match (x) {\n",
                "            1 -> {\n",
                "                bar(b // d\n",
                "                );\n",
                "            }\n",
                "        }\n",
                "    });",
            )
        );
        assert_eq!(
            body("foo(a, // c\nfn () // d\n{\nbar();\n});"),
            "foo(a, // c\n    fn () // d\n    {\n        bar();\n    });"
        );
        // Lambdas that start on the first line of their statement.
        assert_eq!(
            body("ref f = fn ( // c\nint x) {\nreturn x;\n};"),
            "ref f = fn ( // c\n    int x) {\n    return x;\n};"
        );
        assert_eq!(
            body("foo(a, fn () {\nbar();\n} // c\n// d\n);\nbaz();"),
            "foo(a, fn () {\n    bar();\n} // c\n// d\n);\nbaz();"
        );
        assert_eq!(
            body("foo(a, fn () {\nbar();\n}, // c\nb);"),
            "foo(a, fn () {\n    bar();\n}, // c\n    b);"
        );
    }

    #[test]
    fn blocks_of_statements_are_indented_from_the_statement() {
        assert_eq!(
            body("if (a // c\n&& b) {\nfoo();\n} else {\nbar();\n}"),
            "if (a // c\n    && b) {\n    foo();\n} else {\n    bar();\n}"
        );
        assert_eq!(
            body("if (a // c\n&& b) {} // d\nelse {\nbar();\n}"),
            "if (a // c\n    && b) {} // d\nelse {\n    bar();\n}"
        );
        assert_eq!(
            body("match // c\n(x) {\n1 -> // d\n{\nfoo();\n}\n}"),
            "match // c\n    (x) {\n    1 -> // d\n    {\n        foo();\n    }\n}"
        );
        assert_eq!(
            format("name a;\nfn (int a, // p\nint b) {\nbar();\n}\n"),
            "name a;\nfn (int a, // p\n    int b) {\n    bar();\n}\n"
        );
    }

    #[test]
    fn comments_keep_the_line_they_are_on() {
        assert_eq!(
            body("foo(); // trailing\n\n\n// own line\n// another\nbar(); // end"),
            "foo(); // trailing\n\n// own line\n// another\nbar(); // end"
        );
        assert_eq!(
            body("if (x) {\n// only a comment\n}\nwhile (y) { // nothing\n}"),
            "if (x) {\n    // only a comment\n}\nwhile (y) { // nothing\n}"
        );
        assert_eq!(
            format("name a; // c\n// before\nfn () {\n}\n// after\n"),
            "name a; // c\n// before\nfn () {}\n// after\n"
        );
    }

    #[test]
    fn operators_are_not_fused() {
        assert_eq!(body("x = - -y;"), "x = - -y;");
        assert_eq!(body("x = a - -b;"), "x = a - -b;");
        assert_eq!(body("x = a-- - -b;"), "x = a-- - -b;");
        assert_eq!(body("x = !-b;"), "x = !-b;");
        assert_eq!(body("x = - b;"), "x = -b;");
    }

    #[test]
    fn empty_statements_stay() {
        assert_eq!(body(";\nfoo();;"), ";\nfoo();\n;");
    }

    #[test]
    fn nested_functions_start_a_line() {
        assert_eq!(body("int a = 1; fn foo() {}; foo();"), "int a = 1;\nfn foo() {};\nfoo();");
        assert_eq!(body("fn foo(int x){return x;}  ;"), "fn foo(int x) {\n    return x;\n};");
    }

    #[test]
    fn files_with_syntax_errors_are_left_alone() {
        for text in [
            "name a;\n\nfn () {\n    foo(1, 2;\n    bar();\n}\n",
            "name a;\n\nfn () {\n    int x = ;\n    important();\n}\n",
            "name a;\n\nsome garbage here\n\nfn () {\n}\n",
            // The compiler takes none of these.
            "name a;\n\nfn () {\n    foo(); /* c */\n}\n",
            "name a;\n\nfn () {\n    ++x;\n}\n",
            "name a;\n\nMenuMode:1012 {\n}\n",
            "// header\n// more\nname a;\n\nfn () {\n    foo();\n}\n",
            "\nname a;\n\nfn () {}\n",
            "",
        ] {
            assert_eq!(try_format(text), Err(FormatError::SyntaxErrors), "{text}");
        }
    }

    #[test]
    fn text_outside_ascii_stays() {
        let text =
            "name a; // привет\n\nfn () {\n    // ещё 🙂\n    Message(\"Привет\"); // c\n    \
             foo();\n}\n";
        assert_eq!(format(text), text);
    }

    #[test]
    fn line_endings_stay_the_file_s_own() {
        assert_eq!(
            format("name a;\r\n\r\nfn () {\r\n// c\r\nfoo();\r\n\r\n\r\nbar();\r\n}\r\n"),
            "name a;\r\n\r\nfn () {\r\n    // c\r\n    foo();\r\n\r\n    bar();\r\n}\r\n"
        );
    }

    #[test]
    fn files_end_with_one_line_break() {
        assert_eq!(format("name a;\nfn () {}"), "name a;\nfn () {}\n");
        assert_eq!(format("name a;\nfn () {}\n\n\n"), "name a;\nfn () {}\n");
    }

    #[test]
    fn formatted_files_need_no_edit() {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Uri::parse("file://test").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: "name a;\n\nfn () {\n\tfoo();\n}\n".into(),
        });

        let tabs = FormattingOptions { tab_size: 4, insert_spaces: false, ..Default::default() };
        assert_eq!(db.doc(file_id).format(&tabs), Ok(None));
        let spaces = FormattingOptions { tab_size: 2, insert_spaces: true, ..Default::default() };
        let edit = db.doc(file_id).format(&spaces).unwrap().expect("an edit");
        assert_eq!(edit.new_text, "name a;\n\nfn () {\n  foo();\n}\n");
    }

    #[test]
    fn the_edit_covers_the_whole_text() {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Uri::parse("file://test").unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: "name a;\r\nfn () {}   // 🙂!".into(),
        });

        let opts = FormattingOptions { tab_size: 4, insert_spaces: true, ..Default::default() };
        let edit = db.doc(file_id).format(&opts).unwrap().expect("an edit");
        // The emoji is two UTF-16 units.
        assert_eq!(edit.range, Range::new(Position::new(0, 0), Position::new(1, 17)));
        assert_eq!(edit.new_text, "name a;\r\nfn () {} // 🙂!\r\n");
    }

    #[test]
    fn blank_lines_collapse_to_one() {
        assert_eq!(
            format("name a;\n\n\n\nint x;\nfn () {\n\n    foo();\n\n\n    bar();\n\n}\n"),
            "name a;\n\nint x;\nfn () {\n    foo();\n\n    bar();\n}\n"
        );
    }

    #[test]
    fn statements_take_one_line() {
        assert_eq!(body("foo(a,\n    b,\n    c);"), "foo(a, b, c);");
        assert_eq!(body("x = {\n\"a\"::1,\n\"b\"::2\n};"), "x = {\"a\"::1, \"b\"::2};");
        assert_eq!(
            body("if(x){foo();}else   if(y){bar();}else{baz();}"),
            "if (x) {\n    foo();\n} else if (y) {\n    bar();\n} else {\n    baz();\n}"
        );
        assert_eq!(
            body("while(x){break;continue;return;return 1;}"),
            "while (x) {\n    break;\n    continue;\n    return;\n    return 1;\n}"
        );
    }

    #[test]
    fn expressions() {
        assert_eq!(body("x=a+b*c-d/e%f;"), "x = a + b * c - d / e % f;");
        assert_eq!(body("x = a . b ( c ) [ d ] [ e ];"), "x = a.b(c)[d][e];");
        assert_eq!(body("x = ( a [ 0 ] ) . b . c ( );"), "x = (a[0]).b.c();");
        assert_eq!(body("x = ( a + b ) * ! c;"), "x = (a + b) * !c;");
        assert_eq!(body("i ++; j --;"), "i++;\nj--;");
        assert_eq!(body("x = \"a${ b + 1 }c${d}\" + \"\";"), "x = \"a${b + 1}c${d}\" + \"\";");
        assert_eq!(body("x = s[1:2];"), "x = s[1 : 2];");
        assert_eq!(body("x = $ i + # j;"), "x = $i + #j;");
    }

    #[test]
    fn ternaries() {
        assert_eq!(body("x = a?b:c;"), "x = a ? b : c;");
        assert_eq!(body("x = a ? // 1\nb // 2\n: c;"), "x = a ? // 1\n    b // 2\n    : c;");
    }

    #[test]
    fn ternaries_without_a_true_branch() {
        assert_eq!(body("x = a  ?  :  b;"), "x = a ?: b;");
    }
}
