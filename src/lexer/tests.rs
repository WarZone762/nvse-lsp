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
fn a_word_is_a_keyword_or_a_name() {
    use TokenKind::*;

    let words = [
        ("if", IF_KW),
        ("else", ELSE_KW),
        ("while", WHILE_KW),
        ("match", MATCH_KW),
        ("fn", FN_KW),
        ("return", RETURN_KW),
        ("for", FOR_KW),
        ("in", IN_KW),
        ("not", NOT_KW),
        ("version", VERSION_KW),
        ("name", NAME_KW),
        ("continue", CONTINUE_KW),
        ("break", BREAK_KW),
        ("int", INT_TY),
        ("bool", BOOL_TY),
        ("double", DOUBLE_TY),
        ("float", FLOAT_TY),
        ("ref", REF_TY),
        ("string", STRING_TY),
        ("array", ARRAY_TY),
        ("null", NULL),
        ("true", BOOL),
        ("false", BOOL),
        ("GameMode", BLOCK_TYPE),
        ("MenuMode", BLOCK_TYPE),
        ("OnSell", BLOCK_TYPE),
        ("Function", BLOCK_TYPE),
        ("foo", IDENT),
        ("bar1", IDENT),
        ("_a", IDENT),
        ("__a1", IDENT),
        // A part of a keyword and more than one are none.
        ("i", IDENT),
        ("iff", IDENT),
        ("int1", IDENT),
        ("fn_", IDENT),
        ("notin", IDENT),
        ("GameModes", IDENT),
        // And neither is a word that other languages have one of, or the
        // old syntax.
        ("export", IDENT),
        ("var", IDENT),
        ("let", IDENT),
        ("short", IDENT),
        ("long", IDENT),
        ("begin", IDENT),
        ("end", IDENT),
        ("elseif", IDENT),
        ("endif", IDENT),
        ("foreach", IDENT),
        ("do", IDENT),
        ("and", IDENT),
        ("or", IDENT),
    ];
    for (word, kind) in words {
        assert_eq!(lexed(word).0, [(kind, word)]);
        // However it is spelled.
        for word in [word.to_uppercase(), word.to_lowercase()] {
            assert_eq!(lexed(&word).0, [(kind, word.as_str())]);
        }
    }

    for (block, _) in crate::syntax_node::BLOCK_TYPES {
        assert_eq!(lexed(block).0, [(BLOCK_TYPE, block)]);
    }
}

#[test]
fn interpolations_are_lexed_however_they_nest() {
    use TokenKind::*;

    let quote = QUOTE_DOUBLE;
    let open = DOLLAR_LBRACK;
    assert_eq!(kinds(r#""${}""#), [quote, open, RBRACK, quote]);
    assert_eq!(kinds(r#""${1 + 2}""#), [quote, open, NUMBER, PLUS, NUMBER, RBRACK, quote]);
    assert_eq!(lexed(r#""123${1 + 2}""#).0, [
        (quote, "\""),
        (STR_SHARD, "123"),
        (open, "${"),
        (NUMBER, "1"),
        (PLUS, "+"),
        (NUMBER, "2"),
        (RBRACK, "}"),
        (quote, "\""),
    ]);
    assert_eq!(lexed(r#""${a}123""#).0[3..], [(RBRACK, "}"), (STR_SHARD, "123"), (quote, "\"")]);
    assert_eq!(kinds(r#""1${a}2${b}3""#), [
        quote, STR_SHARD, open, IDENT, RBRACK, STR_SHARD, open, IDENT, RBRACK, STR_SHARD, quote
    ]);
    assert_eq!(kinds(r#""${a}${b}""#), [quote, open, IDENT, RBRACK, open, IDENT, RBRACK, quote]);

    // A string in one has its own.
    assert_eq!(kinds(r#""${"${"${}"}"}""#), [
        quote, open, quote, open, quote, open, RBRACK, quote, RBRACK, quote, RBRACK, quote
    ]);
    assert_eq!(lexed(r#""a${"b${c}d"}e""#).0, [
        (quote, "\""),
        (STR_SHARD, "a"),
        (open, "${"),
        (quote, "\""),
        (STR_SHARD, "b"),
        (open, "${"),
        (IDENT, "c"),
        (RBRACK, "}"),
        (STR_SHARD, "d"),
        (quote, "\""),
        (RBRACK, "}"),
        (STR_SHARD, "e"),
        (quote, "\""),
    ]);
    // One that is not in a string is a `$` before a `{`.
    assert_eq!(kinds(r#""${${}}""#), [quote, open, DOLLAR, LBRACK, RBRACK, RBRACK, quote]);
    assert_eq!(kinds("${a}"), [DOLLAR, LBRACK, IDENT, RBRACK]);

    // The quote after one that is open starts a string.
    assert_eq!(lexed(r#""${" + 1"#).0, [
        (quote, "\""),
        (open, "${"),
        (quote, "\""),
        (STR_SHARD, " + 1")
    ]);
}

#[test]
fn a_dollar_without_a_brace_is_text() {
    use TokenKind::*;

    for text in ["$5", "$", "a$", "$ {a}", "$$", "$}", "{$}", "$(a)"] {
        let string = format!("\"{text}\"");
        assert_eq!(lexed(&string).0, [
            (QUOTE_DOUBLE, "\""),
            (STR_SHARD, text),
            (QUOTE_DOUBLE, "\"")
        ]);
        assert_eq!(errors(&string), [""; 0], "{text}");
    }
    // The one before an interpolation is, too.
    assert_eq!(lexed("\"$${a}\"").0[1..3], [(STR_SHARD, "$"), (DOLLAR_LBRACK, "${")]);
}

#[test]
fn a_block_comment_ends_at_a_star_before_a_slash() {
    use TokenKind::*;

    for comment in ["/* a * b / c */", "/* a **/", "/*/ a */", "/***/", "/**/", "/* // */"] {
        let text = format!("{comment} d");
        assert_eq!(lexed(&text).0, [(COMMENT, comment), (IDENT, "d")]);
    }
    // And at the end of the text without one.
    assert_eq!(lexed("/* a * / d").0, [(COMMENT, "/* a * / d")]);
    assert_eq!(lexed("/*/").0, [(COMMENT, "/*/")]);
}

#[test]
fn a_backslash_before_the_end_of_a_line_is_no_escape() {
    // The string ends there, which the parser reports.
    for end in ["\nx", "\r\nx", "\rx", ""] {
        let text = format!("\"abc\\{end}");
        assert_eq!(errors(&text), [""; 0], "{end:?}");
    }
    assert_eq!(lexed("\"abc\\\nx").0, [
        (TokenKind::QUOTE_DOUBLE, "\""),
        (TokenKind::STR_SHARD, "abc\\"),
        (TokenKind::IDENT, "x")
    ]);
    // Anything else after it is one that there isn't.
    assert_eq!(errors("\"abc\\ \nx"), ["\\ "]);
}

#[test]
fn operators_and_punctuation_are_one_token_each() {
    use TokenKind::*;

    let tokens = [
        ("+", PLUS),
        ("++", PLUS_2),
        ("+=", PLUS_EQ),
        ("-", MINUS),
        ("--", MINUS_2),
        ("-=", MINUS_EQ),
        ("->", RARROW),
        ("*", ASTERISK),
        ("*=", ASTERISK_EQ),
        ("/", SLASH),
        ("/=", SLASH_EQ),
        ("%", PERCENT),
        ("%=", PERCENT_EQ),
        ("^", CIRCUMFLEX),
        ("^=", CIRCUMFLEX_EQ),
        ("|", VBAR),
        ("||", VBAR_2),
        ("|=", VBAR_EQ),
        ("&", AMPERSAND),
        ("&&", AMPERSAND_2),
        ("&=", AMPERSAND_EQ),
        ("=", EQ),
        ("==", EQ_2),
        ("!", EXCLAMATION),
        ("!=", EXCLAMATION_EQ),
        ("<", LT),
        ("<=", LT_EQ),
        ("<<", LT_2),
        (">", GT),
        (">=", GT_EQ),
        (">>", GT_2),
        ("~", TILDE),
        ("$", DOLLAR),
        ("#", NUM_SIGN),
        ("{", LBRACK),
        ("}", RBRACK),
        ("[", LSQ_BRACK),
        ("]", RSQ_BRACK),
        ("(", LPAREN),
        (")", RPAREN),
        (",", COMMA),
        (";", SEMICOLON),
        ("?", QUESTION_MARK),
        (":", COLON),
        ("::", COLON_2),
        (".", DOT),
        ("_", UNDERSCORE),
    ];
    for (text, kind) in tokens {
        assert_eq!(lexed(text).0, [(kind, text)]);
        // With nothing between it and what is around it, unless it is one
        // that a name can have.
        if kind != UNDERSCORE {
            let around = format!("a{text}1");
            assert_eq!(lexed(&around).0, [(IDENT, "a"), (kind, text), (NUMBER, "1")], "{text}");
        }
    }
}

#[test]
fn an_operator_is_as_long_as_it_can_be() {
    use TokenKind::*;

    assert_eq!(kinds("+++"), [PLUS_2, PLUS]);
    assert_eq!(kinds("---"), [MINUS_2, MINUS]);
    assert_eq!(kinds("-->"), [MINUS_2, GT]);
    assert_eq!(kinds("+=="), [PLUS_EQ, EQ]);
    assert_eq!(kinds("==="), [EQ_2, EQ]);
    assert_eq!(kinds("!=="), [EXCLAMATION_EQ, EQ]);
    assert_eq!(kinds("<<="), [LT_2, EQ]);
    assert_eq!(kinds(">>="), [GT_2, EQ]);
    assert_eq!(kinds("<=>"), [LT_EQ, GT]);
    assert_eq!(kinds("&&&"), [AMPERSAND_2, AMPERSAND]);
    assert_eq!(kinds("|||"), [VBAR_2, VBAR]);
    assert_eq!(kinds(":::"), [COLON_2, COLON]);
    assert_eq!(kinds("->>"), [RARROW, GT]);
    // And no longer: these have no token of two.
    assert_eq!(kinds("**"), [ASTERISK, ASTERISK]);
    assert_eq!(kinds("%%"), [PERCENT, PERCENT]);
    assert_eq!(kinds("^^"), [CIRCUMFLEX, CIRCUMFLEX]);
    assert_eq!(kinds("!!"), [EXCLAMATION, EXCLAMATION]);
    assert_eq!(kinds("~~"), [TILDE, TILDE]);
    assert_eq!(kinds("~="), [TILDE, EQ]);
    assert_eq!(kinds("$$"), [DOLLAR, DOLLAR]);
    assert_eq!(kinds("##"), [NUM_SIGN, NUM_SIGN]);
    assert_eq!(kinds(".."), [DOT, DOT]);
    assert_eq!(kinds("??"), [QUESTION_MARK, QUESTION_MARK]);
    assert_eq!(kinds("?:"), [QUESTION_MARK, COLON]);
    assert_eq!(kinds("=>"), [EQ, GT]);
    assert_eq!(kinds("<-"), [LT, MINUS]);
}

#[test]
fn a_character_of_no_token_is_an_error_token() {
    use TokenKind::*;

    for text in ["@", "`", "'", "\\", "§", "€", "\u{feff}"] {
        let around = format!("a {text} b");
        assert_eq!(lexed(&around).0, [(IDENT, "a"), (ERROR, text), (IDENT, "b")]);
    }
    // A letter of any alphabet is one of a name.
    assert_eq!(lexed("имя = ñ1").0, [(IDENT, "имя"), (EQ, "="), (IDENT, "ñ1")]);
}

#[test]
fn a_line_ends_in_one_of_three_ways() {
    let split = |text| lines(text).collect_vec();
    assert_eq!(split("a\nb\r\nc\rd"), ["a", "b", "c", "d"]);
    // A `\r` before a `\n` is a part of that end, and any other is one of
    // its own.
    assert_eq!(split("a\r\r\nb\n\rc"), ["a", "", "b", "", "c"]);
    assert_eq!(split("\r\n\r\n"), ["", "", ""]);
    assert_eq!(split("a\n"), ["a", ""]);
    assert_eq!(split("a\r"), ["a", ""]);
    assert_eq!(split("a"), ["a"]);
    assert_eq!(split(""), [""]);
    assert_eq!(split("é\r\n😀\rя"), ["é", "😀", "я"]);

    for (text, ends) in [("", 0), ("a", 0), ("a\n", 1), ("\r\n", 1), ("\n\r", 2), ("\r\r\n\n", 3)] {
        assert_eq!(line_ends(text), ends, "{text:?}");
    }
}
