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

/// Whether a character is of the end of a line. xNVSE ends a line at a `\n`
/// and at a `\r`, and so does a client.
fn is_line_end(c: char) -> bool {
    c == '\n' || c == '\r'
}

/// Whether a character ends a line, which is for the one after it to say: a
/// `\n` does, and a `\r` that no `\n` follows. The `\r` of a `\r\n` is a part
/// of that end, and no end of its own.
pub fn ends_line(c: char, next: Option<char>) -> bool {
    c == '\n' || (c == '\r' && next != Some('\n'))
}

/// The lines of a text, without what ends them. A text that ends with the
/// end of a line has an empty one after it.
pub fn lines(text: &str) -> impl Iterator<Item = &str> {
    gen move {
        let mut start = 0;
        let mut chars = text.char_indices().peekable();
        while let Some((i, c)) = chars.next() {
            if ends_line(c, chars.peek().map(|x| x.1)) {
                // The `\r` of a `\r\n` is before the `\n`.
                let end = if c == '\n' && text[start..i].ends_with('\r') { i - 1 } else { i };
                yield &text[start..end];
                start = i + 1;
            }
        }
        yield &text[start..];
    }
}

/// How many lines end in a text.
pub fn line_ends(text: &str) -> usize {
    lines(text).count() - 1
}

/// What some editors start a file with.
pub const BYTE_ORDER_MARK: char = '\u{feff}';

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum LexerState {
    Normal,
    Str,
}

#[cfg(test)]
mod tests;
