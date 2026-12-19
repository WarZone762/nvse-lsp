use crate::syntax_node::{Token, TokenKind};

/// What the lexer objects to. The parser doesn't see where: a comment isn't
/// one of its tokens, and a string is one token whatever is in it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct LexError {
    pub msg: &'static str,
    pub offset: u32,
    pub len: u32,
}

pub struct Lexer<'a> {
    input: &'a str,
    state_stack: Vec<LexerState>,
    errors: Vec<LexError>,
    /// How many tokens were lexed so far.
    count: usize,
    string_ends: Vec<usize>,
    indices: Vec<(usize, char)>,
    pos: usize,
    byte_pos: usize,

    token_start_pos: usize,
    token_start_byte_pos: usize,

    done: bool,
    steps: u32,
}

impl<'a> Lexer<'a> {
    const STEP_LIMIT: u32 = 15_000_000;

    pub fn new(input: &'a str) -> Self {
        Self {
            input,
            state_stack: vec![],
            errors: vec![],
            count: 0,
            string_ends: vec![],
            indices: input.char_indices().collect(),
            pos: 0,
            byte_pos: 0,

            token_start_pos: 0,
            token_start_byte_pos: 0,

            done: false,
            steps: 0,
        }
    }

    /// A lexer of a text that goes on where this one ended: in the string
    /// or the interpolation that its text leaves open, if it does.
    pub fn followed_by<'b>(&self, text: &'b str) -> Lexer<'b> {
        Lexer { state_stack: self.state_stack.clone(), ..Lexer::new(text) }
    }

    /// The errors of the tokens that were lexed so far.
    pub fn into_errors(self) -> Vec<LexError> {
        self.errors
    }

    /// The tokens, by how many were lexed before each, that have the end of
    /// a line that a string ended with. The parser is out of the string
    /// there, like the lexer, whatever the string still has open.
    pub fn string_ends(&self) -> &[usize] {
        &self.string_ends
    }

    fn next_token(&mut self) -> Option<Token> {
        self.steps += 1;
        if self.steps > Self::STEP_LIMIT {
            panic!("lexer step limit exceeded at {}", self.pos);
        }

        if let Some(c) = self.peek(0) {
            if self.state() == LexerState::Normal {
                if c.is_whitespace() || (c == BYTE_ORDER_MARK && self.pos == 0) {
                    return Some(self.whitespace());
                }

                if c == '/' && self.peek(1) == Some('/') {
                    return Some(self.comment_line());
                }

                if c == '/' && self.peek(1) == Some('*') {
                    return Some(self.comment_block());
                }

                if c.is_ascii_digit() {
                    return Some(self.number());
                }

                if c.is_alphabetic() || (c == '_' && self.underscores_start_ident()) {
                    return Some(self.ident());
                }

                if c == '"' {
                    self.state_stack.push(LexerState::Str);
                    self.next_char();
                    return Some(self.finish_token(TokenKind::QUOTE_DOUBLE));
                }

                if c == '{' {
                    // NVSE ends an interpolation at the next `}`, whatever
                    // was opened in it.
                    if self.state_stack.contains(&LexerState::Str) {
                        self.error("an interpolation can't have a '{', it ends at the next '}'", 1);
                    }
                    self.state_stack.push(LexerState::Normal);
                } else if c == '}' {
                    self.state_stack.pop();
                }

                return Some(self.op_misc());
            } else if is_line_end(c) {
                self.end_strings();
                return self.next_token();
            } else {
                return Some(match c {
                    '"' => {
                        self.state_stack.pop();
                        self.next_char();
                        self.finish_token(TokenKind::QUOTE_DOUBLE)
                    }
                    '$' if self.at_interpolation() => {
                        self.state_stack.push(LexerState::Normal);
                        self.next_char();
                        self.next_char();
                        self.finish_token(TokenKind::DOLLAR_LBRACK)
                    }
                    _ => self.string_shard(),
                });
            }
        }
        if self.done {
            None
        } else {
            self.done = true;
            Some(self.finish_token(TokenKind::EOF))
        }
    }

    fn whitespace(&mut self) -> Token {
        // What a text starts with to say how it is encoded is none of its
        // characters. It is whitespace here, so that the script after it
        // parses as what it is.
        if self.pos == 0 && self.peek(0) == Some(BYTE_ORDER_MARK) {
            self.next_char();
        }

        let mut line_end = None;
        while let Some(c) = self.peek(0)
            && c.is_whitespace()
        {
            if is_line_end(c) {
                line_end.get_or_insert(self.pos);
            }
            self.next_char();
        }

        // An interpolation is code, but it is in a string. The parser
        // reports a quote that is missing, and can't tell why a `}` is.
        if let Some(pos) = line_end
            && self.end_strings()
        {
            self.errors.push(LexError {
                msg: "a string can't span lines",
                offset: pos as _,
                len: 1,
            });
        }

        self.finish_token(TokenKind::WHITESPACE)
    }

    /// Ends the strings that are open where a line ends, and returns whether
    /// one was. A string is on one line, closed or not, and so is all that
    /// is open in it: what follows one that is still being typed is code.
    fn end_strings(&mut self) -> bool {
        let Some(outermost) = self.state_stack.iter().position(|x| *x == LexerState::Str) else {
            return false;
        };
        self.state_stack.truncate(outermost);
        self.string_ends.push(self.count);
        true
    }

    fn comment_line(&mut self) -> Token {
        self.next_char();
        self.next_char();
        while let Some(c) = self.peek(0) {
            if is_line_end(c) {
                break;
            }
            self.next_char();
        }

        self.finish_token(TokenKind::COMMENT)
    }

    /// NVSE has no block comments. One is still a comment here, so that what
    /// is around it parses as what it was meant to be.
    fn comment_block(&mut self) -> Token {
        self.error("block comments are not supported, use '//'", 2);
        self.next_char();
        self.next_char();
        while let Some(c) = self.peek(0) {
            if c == '*' && self.peek(1) == Some('/') {
                self.next_char();
                self.next_char();
                break;
            }
            self.next_char();
        }

        self.finish_token(TokenKind::COMMENT)
    }

    /// A number, or a name that starts with a digit, as NVSE's lexer tells
    /// them apart: a letter makes a name of the digits before it, unless it
    /// is a hex digit, which is part of a number in any base. So `3dNpc` and
    /// `0b12` are names, and `0xFF`, `0b101`, `0b1a` and `1e5` are numbers.
    ///
    /// A `.` that is no part of the number makes a name of the digits before
    /// it, too: `3D.x` is the `x` of `3D`. NVSE does the same with a number
    /// that has a `.` already, which stays a number here, so `1.5.x` is an
    /// error and not the `x` of the `5` of `1`.
    fn number(&mut self) -> Token {
        let is_word = |c: char| c.is_ascii_alphanumeric() || c == '_';

        self.next_char();
        let base = match self.peek(0) {
            Some('b') => 2,
            Some('x') => 16,
            _ => 10,
        };
        if base != 10 {
            self.next_char();
        }

        let mut has_dot = false;
        while let Some(c) = self.peek(0) {
            // The digits of a binary number are its own, and the letters are
            // the ones of any number.
            let is_digit = c.is_ascii_hexdigit() && (base != 2 || !matches!(c, '2'..='9'));
            let is_dot = c == '.'
                && base == 10
                && !has_dot
                && self.peek(1).is_some_and(|x| x.is_ascii_digit());

            if is_dot {
                has_dot = true;
            } else if !is_digit {
                break;
            }
            self.next_char();
        }

        let is_name = match self.peek(0) {
            Some(c) if c.is_ascii_alphanumeric() => !has_dot,
            Some('.') => !has_dot,
            _ => false,
        };
        if is_name {
            while self.peek(0).is_some_and(is_word) {
                self.next_char();
            }
            return self.finish_token(TokenKind::IDENT);
        }

        self.finish_token(TokenKind::NUMBER)
    }

    /// Whether the `_` that the lexer is at starts a name, which it does with
    /// a letter after it and any more of them. Any other `_` is a token.
    fn underscores_start_ident(&self) -> bool {
        let mut n = 1;
        while self.peek(n) == Some('_') {
            n += 1;
        }
        self.peek(n).is_some_and(|c| c.is_alphabetic())
    }

    fn ident(&mut self) -> Token {
        self.next_char();
        while let Some(c) = self.peek(0)
            && (c.is_alphanumeric() || c == '_')
        {
            self.next_char();
        }

        self.finish_token(
            TokenKind::from_str(&self.token_text().to_lowercase()).unwrap_or(TokenKind::IDENT),
        )
    }

    /// Whether the lexer is at the `${` of an interpolation. NVSE takes the
    /// one after a backslash for text, and that backslash is an escaped one:
    /// `\$` is no escape.
    fn at_interpolation(&self) -> bool {
        let after_backslash = self.pos > 0 && self.indices[self.pos - 1].1 == '\\';
        self.peek(0) == Some('$') && self.peek(1) == Some('{') && !after_backslash
    }

    fn string_shard(&mut self) -> Token {
        while let Some(c) = self.peek(0)
            && c != '"'
            && !is_line_end(c)
            && !self.at_interpolation()
        {
            if c == '\\' {
                match self.peek(1) {
                    Some('\\' | 'n' | '"') => (),
                    // The string isn't closed, which is the error to report.
                    None => (),
                    Some(c) if is_line_end(c) => (),
                    Some(_) => {
                        self.error(r#"invalid escape sequence, there are only \\, \n and \""#, 2)
                    }
                }
                self.next_char();
                if self.peek(0).is_some_and(|c| !is_line_end(c)) {
                    self.next_char();
                }
                continue;
            }
            self.next_char();
        }

        self.finish_token(TokenKind::STR_SHARD)
    }

    fn op_misc(&mut self) -> Token {
        let c = self.next_char().unwrap();

        if let Some(next_c) = self.peek(0)
            && (matches!(c, '+' | '-' | '*' | '/' | '%' | '^' | '|' | '&' | '=' | '!' | '<' | '>')
                && next_c == '='
                || matches!(c, '+' | '-' | '|' | '&' | '<' | '>' | ':') && next_c == c
                || c == '-' && next_c == '>')
        {
            self.next_char();
        }

        let text = self.token_text();
        self.finish_token(TokenKind::from_str(text).unwrap_or(TokenKind::ERROR))
    }

    /// An error for the `len` characters that the lexer is at.
    fn error(&mut self, msg: &'static str, len: u32) {
        self.errors.push(LexError { msg, offset: self.pos as _, len });
    }

    fn state(&self) -> LexerState {
        self.state_stack.last().copied().unwrap_or(LexerState::Normal)
    }

    fn finish_token(&mut self, kind: TokenKind) -> Token {
        let t = Token::new(
            kind,
            self.token_start_pos as _,
            (self.pos - self.token_start_pos) as _,
            self.token_start_byte_pos as _,
            (self.byte_pos - self.token_start_byte_pos) as _,
        );

        self.token_start_pos = self.pos;
        self.token_start_byte_pos = self.byte_pos;
        self.count += 1;

        t
    }

    fn token_text(&self) -> &'a str {
        &self.input[self.token_start_byte_pos..self.byte_pos]
    }

    fn next_char(&mut self) -> Option<char> {
        self.steps = 0;

        let next = self.indices.get(self.pos)?;
        self.pos += 1;
        self.byte_pos += next.1.len_utf8();
        Some(next.1)
    }

    fn peek(&self, n: usize) -> Option<char> {
        Some(self.indices.get(self.pos + n)?.1)
    }
}

impl Iterator for Lexer<'_> {
    type Item = Token;

    fn next(&mut self) -> Option<Self::Item> {
        self.next_token()
    }
}

fn is_line_end(c: char) -> bool {
    c == '\n' || c == '\r'
}

/// What some editors start a file with.
pub const BYTE_ORDER_MARK: char = '\u{feff}';

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LexerState {
    Normal,
    Str,
}

#[cfg(test)]
mod test {
    use itertools::Itertools;

    use super::*;

    fn token_from_str(kind: TokenKind, string: &str, offset: usize) -> Token {
        let byte_offset = string.char_indices().nth(offset).map(|x| x.0).unwrap_or(0);
        Token::new(kind, offset as _, string.len() as _, byte_offset as _, string.len() as _)
    }

    fn test_str(string: &str, kind_fn: impl FnOnce() -> TokenKind) {
        let mut lexer = Lexer::new(string);
        assert_eq!(token_from_str(kind_fn(), string, 0), lexer.next().unwrap(), "{string:?}",);
    }

    #[test]
    fn comment() {
        fn test(string: &str) {
            test_str(string.trim_end_matches('\n'), || TokenKind::COMMENT);
        }

        test("//");
        test("//1");
        test("//123");
        test("// ");
        test("// 1");
        test("// 123");
        test("// 123 ");
        test("//\n");
        test("//1\n");
        test("//123\n");
        test("// \n");
        test("// 1\n");
        test("// 123\n");
        test("// 123 \n");
    }

    #[test]
    fn number() {
        fn test(string: &str) {
            test_str(string, || TokenKind::NUMBER);
        }

        test("1");
        test("123");
        test("1.2");
        test("12.3");
        test("1.23");
        test("1.23");

        let mut lexer = Lexer::new(".1");
        assert_eq!(token_from_str(TokenKind::NUMBER, "1", 1), lexer.nth(1).unwrap());

        let mut lexer = Lexer::new("1 .");
        assert_eq!(token_from_str(TokenKind::NUMBER, "1", 0), lexer.next().unwrap());
    }

    #[test]
    fn ident() {
        fn test(string: &str) {
            test_str(string, || {
                TokenKind::from_str(&string.to_lowercase()).unwrap_or(TokenKind::IDENT)
            });
        }

        test("if");
        test("else");
        test("while");
        test("fn");
        test("return");
        test("break");
        test("continue");
        test("for");
        test("name");

        test("MenuMode");
        test("GameMode");

        test("int");
        test("double");
        test("ref");
        test("string");
        test("array");

        test("foo");
        test("bar1");

        test("OnSell");
        test("Function");
        test("version");
        test("bool");
        test("NULL");
        test("_a");
        test("__a1");
        // No keyword of NVSE.
        assert_eq!(kinds("export"), [TokenKind::IDENT]);
    }

    /// The tokens of a text and what the lexer objects to, without the
    /// whitespace and the end of the file.
    fn lexed(text: &str) -> (Vec<(TokenKind, &str)>, Vec<LexError>) {
        let mut lexer = Lexer::new(text);
        let tokens = lexer
            .by_ref()
            .filter(|x| !matches!(x.kind, TokenKind::WHITESPACE | TokenKind::EOF))
            .map(|x| (x.kind, x.text(text)))
            .collect();
        (tokens, lexer.into_errors())
    }

    fn kinds(text: &str) -> Vec<TokenKind> {
        lexed(text).0.into_iter().map(|x| x.0).collect()
    }

    /// What each error covers of the text.
    fn errors(text: &str) -> Vec<String> {
        let cover = |x: LexError| text.chars().skip(x.offset as usize).take(x.len as usize);
        lexed(text).1.into_iter().map(|x| cover(x).collect()).collect()
    }

    #[test]
    fn numbers_have_three_bases() {
        use TokenKind::*;

        for number in ["0xFF", "0xabCD", "0b101", "0", "007", "1.5"] {
            assert_eq!(lexed(number).0, [(NUMBER, number)]);
        }
        // Only a digit follows the dot of a number, and only once.
        assert_eq!(lexed("1.2.3").0, [(NUMBER, "1.2"), (DOT, "."), (NUMBER, "3")]);
        assert_eq!(lexed("1.5 .x").0, [(NUMBER, "1.5"), (DOT, "."), (IDENT, "x")]);
    }

    #[test]
    fn a_dot_makes_a_name_of_the_digits_before_it() {
        use TokenKind::*;

        for name in ["3D", "123", "1e5", "0x1F", "0b101"] {
            let text = format!("{name}.x");
            assert_eq!(lexed(&text).0, [(IDENT, name), (DOT, "."), (IDENT, "x")]);
        }
        assert_eq!(kinds("1."), [IDENT, DOT]);
        // A decimal number has no `.`, which a number of another base is.
        assert_eq!(lexed("0x1.5").0, [(IDENT, "0x1"), (DOT, "."), (NUMBER, "5")]);
        // The `.` of a number is no such one, and the number stays one.
        assert_eq!(lexed("1.5").0, [(NUMBER, "1.5")]);
        assert_eq!(lexed("1.5.x").0, [(NUMBER, "1.5"), (DOT, "."), (IDENT, "x")]);
        assert_eq!(kinds("f(3D).x"), [IDENT, LPAREN, NUMBER, RPAREN, DOT, IDENT]);
    }

    #[test]
    fn hex_digits_are_part_of_any_number() {
        use TokenKind::*;

        // Which makes numbers of what would be an exponent anywhere else.
        assert_eq!(lexed("1e5").0, [(NUMBER, "1e5")]);
        assert_eq!(lexed("1e-5").0, [(NUMBER, "1e"), (MINUS, "-"), (NUMBER, "5")]);
        assert_eq!(lexed("2ab").0, [(NUMBER, "2ab")]);
        assert_eq!(lexed("1.5e3").0, [(NUMBER, "1.5e3")]);
        // A binary number has them after its own digits.
        assert_eq!(lexed("0b1a").0, [(NUMBER, "0b1a")]);
        assert_eq!(lexed("0bF0").0, [(NUMBER, "0bF0")]);
    }

    #[test]
    fn another_letter_makes_a_name_of_a_number() {
        use TokenKind::*;

        for name in ["3dNpc", "1q", "0XFF", "0b102", "0b1a2", "0b1g", "188TradingPost", "1st_ref"] {
            assert_eq!(lexed(name).0, [(IDENT, name)]);
        }
        assert_eq!(lexed("1_a").0, [(NUMBER, "1"), (IDENT, "_a")]);
    }

    #[test]
    fn an_underscore_is_a_token_without_a_letter_after_it() {
        use TokenKind::*;

        assert_eq!(kinds("_"), [UNDERSCORE]);
        assert_eq!(kinds("__"), [UNDERSCORE, UNDERSCORE]);
        assert_eq!(kinds("_1"), [UNDERSCORE, NUMBER]);
        assert_eq!(kinds("[_, _]"), [LSQ_BRACK, UNDERSCORE, COMMA, UNDERSCORE, RSQ_BRACK]);
        assert_eq!(kinds("_a __b a_"), [IDENT, IDENT, IDENT]);
    }

    #[test]
    fn a_block_comment_is_a_comment_and_an_error() {
        use TokenKind::*;

        let text = "a /* b\n c */ d /* e";
        assert_eq!(kinds(text), [IDENT, COMMENT, IDENT, COMMENT]);
        assert_eq!(errors(text), ["/*", "/*"]);
        // Not in a string or a line comment.
        assert_eq!(errors("\"/* a */\" // /* b */"), [""; 0]);
    }

    #[test]
    fn a_byte_order_mark_is_whitespace_where_a_text_starts() {
        use TokenKind::*;

        let all = |text| Lexer::new(text).map(|x| x.kind).collect::<Vec<_>>();
        assert_eq!(all("\u{feff}name"), [WHITESPACE, NAME_KW, EOF]);
        // With the whitespace after it.
        assert_eq!(all("\u{feff} \n name"), [WHITESPACE, NAME_KW, EOF]);
        assert_eq!(all("\u{feff}"), [WHITESPACE, EOF]);
        assert_eq!(errors("\u{feff}\"a\""), [""; 0]);

        // It is no character of a script anywhere else.
        assert_eq!(kinds("name\u{feff}"), [NAME_KW, ERROR]);
        assert_eq!(kinds(" \u{feff}name"), [ERROR, NAME_KW]);
    }

    #[test]
    fn a_string_ends_with_its_line() {
        use TokenKind::*;

        let text = "\"abc\nx = 1;";
        assert_eq!(kinds(text), [QUOTE_DOUBLE, STR_SHARD, IDENT, EQ, NUMBER, SEMICOLON]);
        // The parser reports the quote that is missing.
        assert_eq!(errors(text), [""; 0]);

        assert_eq!(kinds("\"abc\\\r\nx"), [QUOTE_DOUBLE, STR_SHARD, IDENT]);
        assert_eq!(kinds("\"\nx"), [QUOTE_DOUBLE, IDENT]);
    }

    #[test]
    fn an_interpolation_is_on_the_line_of_its_string() {
        use TokenKind::*;

        assert_eq!(errors("\"a ${b} c\""), [""; 0]);
        // The string ends where the line does, and what follows is code.
        let text = "\"v: ${a\n} else {";
        assert_eq!(errors(text), ["\n"]);
        assert_eq!(kinds(text), [
            QUOTE_DOUBLE,
            STR_SHARD,
            DOLLAR_LBRACK,
            IDENT,
            RBRACK,
            ELSE_KW,
            LBRACK
        ]);
        assert_eq!(errors("\"${a\n\"${b\r\n"), ["\n", "\r"]);
        // A block has its own lines.
        assert_eq!(errors("\"a\"; {\n}"), [""; 0]);
    }

    #[test]
    fn all_that_is_open_in_a_string_ends_on_its_line() {
        use TokenKind::*;

        // No `}` of the next line is one of the string, or of a string in it.
        let text = "\"${ f(\"a${ {b\n} } } x";
        assert_eq!(kinds(text), [
            QUOTE_DOUBLE,
            DOLLAR_LBRACK,
            IDENT,
            LPAREN,
            QUOTE_DOUBLE,
            STR_SHARD,
            DOLLAR_LBRACK,
            LBRACK,
            IDENT,
            RBRACK,
            RBRACK,
            RBRACK,
            IDENT
        ]);
        assert_eq!(errors(text), ["{", "\n"]);

        // Where the line ends in the text of a string, the parser reports
        // the quote, and the strings around that one end as well.
        let text = "\"${ f(\"abc\n} x";
        assert_eq!(errors(text), [""; 0]);
        assert_eq!(kinds(text)[6..], [RBRACK, IDENT]);
    }

    #[test]
    fn the_end_of_a_string_at_the_end_of_its_line_is_kept() {
        let ends = |text: &str| {
            let mut lexer = Lexer::new(text);
            let tokens = lexer.by_ref().collect_vec();
            let ends = lexer.string_ends().iter().map(|x| tokens[*x].text(text).to_string());
            ends.collect_vec()
        };

        // By the token that has the end of the line.
        assert_eq!(ends("\"a\" \"b\nc \"d${e \n f"), ["\n", " \n "]);
        assert_eq!(ends("\"a\"\n\"b${c}\"\n"), [""; 0]);
        // Once for all of the strings that end there.
        assert_eq!(ends("\"${ \"a${ \"b\n"), ["\n"]);
    }

    #[test]
    fn an_interpolation_has_no_brace_on_its_line() {
        assert_eq!(errors("\"${ {1::2} }\""), ["{"]);
        assert_eq!(errors("\"${ f(\"${ fn () {} }\") }\""), ["{"]);
        assert_eq!(errors("\"a{b}${ f(\"{\") }\" {}"), [""; 0]);
        // The code after a string that is still being typed has its own.
        let text = "x = \"v: ${y\nfoo();\nif (z) {\n}\n{ {} }";
        assert_eq!(errors(text), ["\n"]);
    }

    #[test]
    fn strings_have_three_escapes() {
        assert_eq!(errors(r#""a\\b\nc\"d""#), [""; 0]);
        assert_eq!(errors(r#""a\tb\qc\$d""#), ["\\t", "\\q", "\\$"]);
        // The dollar of an interpolation can't be escaped.
        let text = r#""\${a}""#;
        assert_eq!(errors(text), ["\\$"]);
        assert_eq!(kinds(text), [
            TokenKind::QUOTE_DOUBLE,
            TokenKind::STR_SHARD,
            TokenKind::QUOTE_DOUBLE
        ]);
    }

    #[test]
    fn an_interpolation_is_not_after_a_backslash() {
        use TokenKind::*;

        // Not even an escaped one, which is the only one a `$` can follow.
        for text in [r#""a\\${b +}""#, r#""\\\\${b}""#] {
            assert_eq!(kinds(text), [QUOTE_DOUBLE, STR_SHARD, QUOTE_DOUBLE]);
            assert_eq!(errors(text), [""; 0]);
        }
        assert_eq!(kinds(r#""${a}\\${b}""#), [
            QUOTE_DOUBLE,
            DOLLAR_LBRACK,
            IDENT,
            RBRACK,
            STR_SHARD,
            QUOTE_DOUBLE
        ]);
        // Anything between the two makes it one again.
        assert_eq!(kinds(r#""\\ ${b}""#), [
            QUOTE_DOUBLE,
            STR_SHARD,
            DOLLAR_LBRACK,
            IDENT,
            RBRACK,
            QUOTE_DOUBLE
        ]);
    }

    #[test]
    fn string_shard() {
        fn test(string: &str) {
            let string = string.trim();
            let mut lexer = Lexer::new(string);
            assert_eq!(
                token_from_str(TokenKind::STR_SHARD, &string[1..string.len() - 1], 1),
                lexer.nth(1).unwrap(),
                "{string:?}",
            );
        }

        let string = r#"   ""   "#.trim();
        let mut lexer = Lexer::new(string);
        assert_eq!(
            token_from_str(TokenKind::QUOTE_DOUBLE, "\"", 1),
            lexer.nth(1).unwrap(),
            "{string:?}",
        );

        test(r#"   "1"   "#);
        test(r#"   "123"   "#);
        test(r#"   "\""   "#);
        test(r#"   "\"\""   "#);
        test(r#"   "\"123\""   "#);
        test(r#"   "\"123\\"   "#);

        let string = r#"   "\"123\"   "#.trim();
        let mut lexer = Lexer::new(string);
        assert_eq!(
            token_from_str(TokenKind::STR_SHARD, &string[1..], 1),
            lexer.nth(1).unwrap(),
            "{string:?}",
        );

        test(r#"   "\n"   "#);
        test(r#"   "\n\n"   "#);
        test(r#"   "\n1\n"   "#);
        test(r#"   "\n134\n"   "#);
        test(r#"   "123\n134\n13"   "#);
    }

    #[test]
    fn string_template() {
        fn test(string: &str) {
            let string = string.trim();
            let lexer = Lexer::new(string);
            let mut ts = lexer.collect_vec();
            ts.drain(..);
        }

        test(r#"   "${"   "#);
        test(r#"   "$}"   "#);
        test(r#"   "${}"   "#);
        test(r#"   "${1 + 2}"   "#);
        test(r#"   "123${1 + 2}"   "#);
        test(r#"   "${1 + 2}123"   "#);
        test(r#"   "123${1 + 2}123"   "#);
        test(r#"   "${${}}"   "#);
        test(r#"   "${${123}}"   "#);
        test(r#"   "${${"${"${}"}"}}"   "#);
    }

    #[test]
    fn ops_misc() {
        fn test(string: &str) {
            test_str(string, || TokenKind::from_str(string).unwrap());
        }

        test("+");
        test("++");
        test("+=");
        test("-");
        test("--");
        test("-=");
        test("*");
        test("*=");
        test("/");
        test("/=");
        test("%");
        test("%=");
        test("^");
        test("^=");
        test("|=");
        test("&=");
        test("=");
        test("==");
        test("!");
        test("!=");
        test("<");
        test("<=");
        test(">");
        test(">=");
        test("<<");
        test(">>");
        test("|");
        test("||");
        test("&");
        test("&&");
        test("~");
        test("$");
        test("#");
        test("{");
        test("[");
        test("(");
        test("}");
        test("]");
        test(")");
        test(",");
        test(";");
        test("?");
        test(":");
        test("::");
        test(".");
    }
}
