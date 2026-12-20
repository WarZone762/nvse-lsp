use std::fs;

use tower_lsp_server::gen_lsp_types::FormattingOptions;

use super::*;
use crate::{
    db::Database,
    test_support::{Fixture, add_doc, fixtures},
    tree_builder::parse_str,
};

/// Whether a text has what the formatter leaves a file alone for. A warning
/// is none of that: the tree of a file that has one is whole.
fn has_errors(text: &str) -> bool {
    parse_str(text).1.iter().any(|x| x.severity == DiagnosticSeverity::Error)
}

fn try_format(text: &str) -> Result<String, FormatError> {
    let mut db = Database::new();
    let file_id = add_doc(&mut db, "test", text);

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

#[test]
fn formatting_a_fixture_changes_only_its_whitespace_and_only_once() {
    for Fixture { name, text } in fixtures("gek") {
        if has_errors(&text) {
            assert_eq!(try_format(&text), Err(FormatError::SyntaxErrors), "{name}");
            continue;
        }

        // The fixtures are close to formatted, so they also go through
        // the formatter with their lines broken anywhere.
        let texts = (0..4).map(|seed| respaced(&text, seed));
        for text in [text.clone()].into_iter().chain(texts) {
            let formatted = format(&text);
            assert!(same_tokens(&text, &formatted), "{name}: tokens changed:\n{formatted}");
            assert!(!has_errors(&formatted), "{name}: syntax errors:\n{formatted}");
            similar_asserts::assert_eq!(format(&formatted), formatted, "{name}: not idempotent");
        }
    }
}

/// The formatted text of every script of `test_data/new_compiler` is the one
/// in the `.fmt.snap` file next to it, which is what says where the formatter
/// puts each token: the test above takes any whitespace that it can take
/// twice. `cargo insta review` goes through the texts that are something
/// else.
#[test]
fn a_script_formats_into_the_text_next_to_it() {
    insta::glob!("../../../test_data/new_compiler", "**/*.gek", |path| {
        let text = fs::read_to_string(path).expect("failed to read the script");

        let stem = path.file_stem().and_then(|x| x.to_str()).expect("invalid file name");
        insta::with_settings!({
            snapshot_path => path.parent().expect("a script is in a folder"),
            prepend_module_to_snapshot => false,
            // The one that `glob!` has for the file, which the path is
            // in place of.
            snapshot_suffix => "",
            omit_expression => true,
        }, {
            insta::assert_snapshot!(format!("{stem}.fmt"), format(&text));
        });
    });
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
    assert_eq!(body("foo(a, // c\nb, // d\n);\nbar();"), "foo(a, // c\n    b, // d\n);\nbar();");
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
fn what_parses_is_formatted_whatever_else_is_wrong_with_it() {
    // The compiler takes none of these, and the tree of each is whole.
    assert_eq!(body("break ;continue;"), "break;\ncontinue;");
    assert_eq!(body("x  =  4294967296;"), "x = 4294967296;");
    assert_eq!(body("int n; string  n;  n = fn () {};"), "int n;\nstring n;\nn = fn () {};");
    assert_eq!(
        body("match (x) { 1 -> {} }  match (y) { 2 -> {} }"),
        "match (x) {\n    1 -> {}\n}\nmatch (y) {\n    2 -> {}\n}"
    );
}

#[test]
fn text_outside_ascii_stays() {
    let text = "name a; // привет\n\nfn () {\n    // ещё 🙂\n    Message(\"Привет\"); // c\n    \
                foo();\n}\n";
    assert_eq!(format(text), text);
}

#[test]
fn line_endings_stay_the_file_s_own() {
    assert_eq!(
        format("name a;\r\n\r\nfn () {\r\n// c\r\nfoo();\r\n\r\n\r\nbar();\r\n}\r\n"),
        "name a;\r\n\r\nfn () {\r\n    // c\r\n    foo();\r\n\r\n    bar();\r\n}\r\n"
    );
    // A `\r` alone ends a line as well, for xNVSE and for a client.
    assert_eq!(
        format("name a;\r\rfn () {\r// c\rfoo(); // d\r\r\rbar();\r}\r"),
        "name a;\r\rfn () {\r    // c\r    foo(); // d\r\r    bar();\r}\r"
    );
    // A file with more than one kind has the one that Windows has.
    assert_eq!(format("name a;\nfn () {\r// c\r\n}"), "name a;\r\nfn () {\r\n    // c\r\n}\r\n");
    assert_eq!(format("name a;\rfn () {\n// c\r}"), "name a;\nfn () {\n    // c\n}\n");
    // And a file of one line has none to go by.
    assert_eq!(format("name a; fn () {}"), "name a;\nfn () {}\n");
}

#[test]
fn files_end_with_one_line_break() {
    assert_eq!(format("name a;\nfn () {}"), "name a;\nfn () {}\n");
    assert_eq!(format("name a;\nfn () {}\n\n\n"), "name a;\nfn () {}\n");
}

#[test]
fn formatted_files_need_no_edit() {
    let mut db = Database::new();
    let file_id = add_doc(&mut db, "test", "name a;\n\nfn () {\n\tfoo();\n}\n");

    let tabs = FormattingOptions { tab_size: 4, insert_spaces: false, ..Default::default() };
    assert_eq!(db.doc(file_id).format(&tabs), Ok(None));
    let spaces = FormattingOptions { tab_size: 2, insert_spaces: true, ..Default::default() };
    let edit = db.doc(file_id).format(&spaces).unwrap().expect("an edit");
    assert_eq!(edit.new_text, "name a;\n\nfn () {\n  foo();\n}\n");
}

#[test]
fn the_edit_covers_the_whole_text() {
    let mut db = Database::new();
    let file_id = add_doc(&mut db, "test", "name a;\r\nfn () {}   // 🙂!");

    let opts = FormattingOptions { tab_size: 4, insert_spaces: true, ..Default::default() };
    let edit = db.doc(file_id).format(&opts).unwrap().expect("an edit");
    // The emoji is two UTF-16 units.
    assert_eq!(edit.range, Range::new(Position::new(0, 0), Position::new(1, 17)));
    assert_eq!(edit.new_text, "name a;\r\nfn () {} // 🙂!\r\n");

    // A client counts the lines that a `\r` alone ends, and keeps what an
    // edit that ends on the first one leaves.
    let file_id = add_doc(&mut db, "test", "name a;\rfn () {}   // c\r\r");
    let edit = db.doc(file_id).format(&opts).unwrap().expect("an edit");
    assert_eq!(edit.range, Range::new(Position::new(0, 0), Position::new(3, 0)));
    assert_eq!(edit.new_text, "name a;\rfn () {} // c\r");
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
fn binary_operators_are_spaced_and_other_tokens_are_tight() {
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
fn a_ternary_is_spaced_around_its_question_mark_and_colon() {
    assert_eq!(body("x = a?b:c;"), "x = a ? b : c;");
    assert_eq!(body("x = a ? // 1\nb // 2\n: c;"), "x = a ? // 1\n    b // 2\n    : c;");
}

#[test]
fn a_ternary_without_a_true_branch_keeps_its_marks_together() {
    assert_eq!(body("x = a  ?  :  b;"), "x = a ?: b;");
}

#[test]
fn a_pair_outside_of_a_map_is_spaced_like_any_operator() {
    assert_eq!(body("x = a::b;"), "x = a :: b;");
    assert_eq!(body("x = a  ::  b+c;"), "x = a :: b + c;");
    // And one in a map is not.
    assert_eq!(body("x = {a :: b, \"k\" :: -1};"), "x = {a::b, \"k\"::-1};");
}

#[test]
fn comments_end_with_their_text() {
    assert_eq!(body("foo(); // c  \t\n// d \nbar();"), "foo(); // c\n// d\nbar();");
    assert_eq!(body("//  e  \nfoo();"), "//  e\nfoo();");
    assert_eq!(format("name a; // c \r\nfn () {} //\t\r\n"), "name a; // c\r\nfn () {} //\r\n");
}

#[test]
fn interpolations_keep_what_is_between_them() {
    assert_eq!(body("x = \"${ a }${ b }\";"), "x = \"${a}${b}\";");
    assert_eq!(body("x = \"a${ b }${ c }d${ e } ${ f }\";"), "x = \"a${b}${c}d${e} ${f}\";");
    assert_eq!(body("x = \"${ \"${ a }${ b }\" }\";"), "x = \"${\"${a}${b}\"}\";");
}

#[test]
fn a_file_with_warnings_is_formatted() {
    // The compiler takes each of these for something, and so does the
    // formatter.
    let text = "name a;\nGameMode {\nx=0B101;\nfor(int i=0;i<3;){}\nreturn 1;\n}\n";
    assert!(!parse_str(text).1.is_empty() && !has_errors(text));
    assert_eq!(
        format(text),
        "name a;\nGameMode {\n    x = 0B101;\n    for (int i = 0; i < 3;) {}\n    return 1;\n}\n"
    );
}

#[test]
fn an_error_says_why_a_file_is_not_formatted() {
    assert_eq!(FormatError::SyntaxErrors.to_string(), "the file has syntax errors");
    assert_eq!(
        FormatError::TokensChanged.to_string(),
        "formatting would change more than whitespace"
    );
}
