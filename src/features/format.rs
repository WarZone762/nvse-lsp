use std::fmt;

use tower_lsp::lsp_types::{DiagnosticSeverity, FormattingOptions, Position, Range, TextEdit};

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
        if self.meta.diagnostics.iter().any(|x| x.severity == DiagnosticSeverity::ERROR) {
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
        // client counts in UTF-16, and would keep what a shorter range leaves.
        let last_line = self.text.rsplit('\n').next().unwrap_or_default();
        let end = Position::new(
            self.text.matches('\n').count() as u32,
            last_line.encode_utf16().count() as u32,
        );

        Ok(Some(TextEdit { range: Range::new(Position::new(0, 0), end), new_text: formatted }))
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

    /// How many blocks are open.
    indent: usize,
    /// The token that was written last.
    prev: Option<Tok<'a>>,
    /// The line breaks in the whitespace after `prev`.
    newlines: usize,
    /// Whether the next token starts an item, a statement or a match arm,
    /// each of which starts a line.
    line_start: bool,
    /// Whether a statement is under way, which a line break then continues.
    mid_stmt: bool,
    /// Whether the `{` of the innermost block is on the line being written.
    brace_on_line: bool,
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
            indent: 0,
            prev: None,
            newlines: 0,
            line_start: false,
            mid_stmt: false,
            brace_on_line: false,
        }
    }

    fn format(mut self, root: &Node) -> String {
        self.node(root);
        if self.prev.is_some() {
            self.out.push_str(self.eol);
        }
        self.out
    }

    fn node(&mut self, node: &Node) {
        for (i, child) in node.children.iter().enumerate() {
            match child {
                NodeOrToken::Token(x) => self.token(x, node.kind, i == 0),
                NodeOrToken::Node(x) => {
                    let own_line = starts_line(node.kind, x.kind);
                    self.line_start |= own_line;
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
        if cur.closes_block() {
            self.indent = self.indent.saturating_sub(1);
        }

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
                self.brace_on_line = false;
            }
        }
        self.out.push_str(cur.text);

        if cur.kind != TokenKind::COMMENT {
            self.line_start = false;
            // What follows a block or the script's name is a new statement
            // or the rest of this one, and neither needs more indentation.
            self.mid_stmt = !(cur.opens_block() || cur.closes_block() || cur.ends_script_name());
        }
        if cur.opens_block() {
            self.indent += 1;
        }
        if cur.opens_block() || cur.closes_block() {
            self.brace_on_line = cur.opens_block();
        }
        self.prev = Some(cur);
        self.newlines = 0;
    }

    fn gap(&self, cur: &Tok<'_>) -> Gap {
        let Some(prev) = &self.prev else { return Gap::None };
        // Nothing but a line break ends a `//` comment.
        let broken = self.newlines > 0 || prev.is_line_comment();

        if cur.closes_block() {
            return if prev.opens_block() {
                Gap::None
            } else if self.brace_on_line && !prev.is_line_comment() {
                // `{ /* nothing */ }`
                Gap::Space
            } else {
                Gap::Line { blank: false, indent: self.indent }
            };
        }

        let blank = self.newlines > 1 && !prev.opens_block();
        let continued = |mid_stmt: bool| self.indent + usize::from(mid_stmt);

        if cur.kind == TokenKind::COMMENT {
            if broken {
                Gap::Line { blank, indent: continued(self.mid_stmt) }
            } else if prev.glues_right() && !cur.is_line_comment() {
                Gap::None
            } else {
                Gap::Space
            }
        } else if self.line_start {
            Gap::Line { blank, indent: self.indent }
        } else if prev.kind == TokenKind::COMMENT {
            if broken {
                Gap::Line { blank, indent: continued(self.mid_stmt && !cur.opens_block()) }
            } else if cur.glues_left() {
                Gap::None
            } else {
                Gap::Space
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
        matches!((x.kind, x.parent), (DOT, _) | (COLON_2, N::KV_PAIR) | (COLON, N::BLOCK_TYPE_ITEM))
    };

    a.glues_right()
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
            (LPAREN, N::ARG_LIST) | (LSQ_BRACK, N::SUBSCRIPT_EXPR) | (_, N::POSTFIX_EXPR)
        )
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
    fn is_line_comment(&self) -> bool {
        self.kind == TokenKind::COMMENT && self.text.starts_with("//")
    }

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

    /// Whether nothing separates the token from what follows it, a comment
    /// included.
    fn glues_right(&self) -> bool {
        match self.kind {
            TokenKind::LPAREN | TokenKind::LSQ_BRACK | TokenKind::DOLLAR_LBRACK => true,
            TokenKind::LBRACK => self.parent == NodeKind::LIT_MAP,
            _ => false,
        }
    }

    /// Whether nothing separates the token from what precedes it, a comment
    /// included.
    fn glues_left(&self) -> bool {
        match self.kind {
            TokenKind::RPAREN | TokenKind::RSQ_BRACK | TokenKind::COMMA | TokenKind::SEMICOLON => {
                true
            }
            TokenKind::RBRACK => {
                matches!(self.parent, NodeKind::LIT_MAP | NodeKind::STR_SHARD_EXPR)
            }
            _ => false,
        }
    }
}

#[cfg(test)]
mod test {
    use tower_lsp::lsp_types::{FormattingOptions, TextDocumentItem, Url};

    use super::*;
    use crate::{db::Database, tree_builder::parse_str};

    fn try_format(text: &str) -> Result<String, FormatError> {
        let mut db = Database::new();
        let file_id = db.add_doc(TextDocumentItem {
            uri: Url::parse("file://test").unwrap(),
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
        for (i, token) in tokens.iter().enumerate() {
            if token.kind != TokenKind::WHITESPACE {
                prev = token.text(text);
                out.push_str(prev);
                continue;
            }

            let next = tokens.get(i + 1).map_or("", |x| x.text(text));
            let gaps: &[&str] = if prev.starts_with("//") {
                &["\n", "\n\n\n", " \n\t"]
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
        assert!(!same_tokens("foo(a, /* why */ b);", "foo(a, b);"));
        assert!(!same_tokens("int a, b;", "int a;"));
        assert!(!same_tokens("\"a b\"", "\"a  b\""));
    }

    #[test]
    fn comments_before_the_name_stay() {
        let text = "// header\n// more\nname a;\n\nfn () {\n    foo();\n}\n";
        assert_eq!(format(text), text);
    }

    #[test]
    fn every_declared_name_stays() {
        assert_eq!(body("int a,b ,c;"), "int a, b, c;");
        assert_eq!(body("int a, b=2;"), "int a, b = 2;");
    }

    #[test]
    fn exports_stay_exported() {
        assert_eq!(format("name a;\nexport   int x;\n"), "name a;\nexport int x;\n");
        assert_eq!(body("export int x = 1;"), "export int x = 1;");
    }

    #[test]
    fn block_types_keep_their_parameter() {
        assert_eq!(
            format("name a;\nMenuMode : 1012 {\nfoo();\n}\nGameMode{}\n"),
            "name a;\nMenuMode:1012 {\n    foo();\n}\nGameMode {}\n"
        );
    }

    #[test]
    fn for_headers_keep_their_parts_in_place() {
        assert_eq!(body("for (i = 0;i < 10;i += 1) {}"), "for (i = 0; i < 10; i += 1) {}");
        assert_eq!(body("for (int i = 0; ; i += 1) {}"), "for (int i = 0;; i += 1) {}");
        assert_eq!(body("for (; i < 10; i++) {}"), "for (; i < 10; i++) {}");
        assert_eq!(body("for (int i = 0; i < 10;) {}"), "for (int i = 0; i < 10;) {}");
        assert_eq!(body("for ( ; ; ) {}"), "for (;;) {}");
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
    }

    #[test]
    fn comments_between_list_elements_stay() {
        assert_eq!(body("foo(a, /* why */ b);"), "foo(a, /* why */ b);");
        assert_eq!(body("x = [1, /* two */ 2];"), "x = [1, /* two */ 2];");
        assert_eq!(
            format("name a;\nfn (int a, /* p */ int b) {}\n"),
            "name a;\nfn (int a, /* p */ int b) {}\n"
        );
    }

    #[test]
    fn comments_inside_brackets_hug_them() {
        assert_eq!(body("foo( /* c */x /* d */ );"), "foo(/* c */ x /* d */);");
        assert_eq!(body("x = [ /* c */1,2 /* d */];"), "x = [/* c */ 1, 2 /* d */];");
        assert_eq!(body("x = { /* c */\"k\"::v /* d */};"), "x = {/* c */ \"k\"::v /* d */};");
        assert_eq!(
            body("string s = \"${ /* c */x /* d */ }\";"),
            "string s = \"${/* c */ x /* d */}\";"
        );
        assert_eq!(body("x /* c */++;"), "x /* c */ ++;");
        assert_eq!(body("x = obj./* c */field;"), "x = obj. /* c */ field;");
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
    fn comments_keep_the_line_they_are_on() {
        assert_eq!(
            body("foo(); // trailing\n\n\n// own line\n/* block */\nbar(); /* end */"),
            "foo(); // trailing\n\n// own line\n/* block */\nbar(); /* end */"
        );
        assert_eq!(
            body("if (x) {\n// only a comment\n}\nwhile (y) { /* nothing */ }"),
            "if (x) {\n    // only a comment\n}\nwhile (y) { /* nothing */ }"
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
        assert_eq!(body("x = a - --b;"), "x = a - --b;");
        assert_eq!(body("x = - --b;"), "x = - --b;");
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
            uri: Url::parse("file://test").unwrap(),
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
            uri: Url::parse("file://test").unwrap(),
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
        assert_eq!(body("x = a . b ( c ) [ d ] . e;"), "x = a.b(c)[d].e;");
        assert_eq!(body("x = ( a + b ) * ! c;"), "x = (a + b) * !c;");
        assert_eq!(body("i ++; j --;"), "i++;\nj--;");
        assert_eq!(body("x = \"a${ b + 1 }c${d}\" + \"\";"), "x = \"a${b + 1}c${d}\" + \"\";");
        assert_eq!(body("x = s[1:2];"), "x = s[1 : 2];");
        assert_eq!(body("x = $ i + # j;"), "x = $i + #j;");
    }

    #[test]
    fn ternaries() {
        assert_eq!(body("x = a?b:c;"), "x = a ? b : c;");
        assert_eq!(
            body("x = a ? /* 1 */ b /* 2 */ : /* 3 */ c;"),
            "x = a ? /* 1 */ b /* 2 */ : /* 3 */ c;"
        );
    }

    #[test]
    fn ternaries_without_a_true_branch() {
        assert_eq!(body("x = a  ?  :  b;"), "x = a ?: b;");
        assert_eq!(body("x = a ? /* 1 */ : /* 2 */ b;"), "x = a ? /* 1 */ : /* 2 */ b;");
    }
}
