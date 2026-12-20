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
fn a_comment_is_one_token() {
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
fn a_number_is_one_token() {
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
fn a_word_is_a_keyword_or_a_name() {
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
fn the_text_of_a_string_is_one_token() {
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
fn interpolations_are_lexed_however_they_nest() {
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
fn operators_and_punctuation_are_one_token_each() {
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
