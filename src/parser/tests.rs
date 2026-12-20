use std::fs;

use tower_lsp_server::gen_lsp_types::DiagnosticSeverity;

use super::Parser;
use crate::{
    ast::AstNode,
    doc::LineIndex,
    syntax_node::{BLOCK_TYPES, Node, NodeKind, NodeOrToken, TokenKind},
    test_support::{in_fn, nested_scripts},
    tree_builder::{Diagnostic, generate_ast, parse_str},
};

/// The tree of every script of `test_data/new_compiler` is the one in the
/// `.snap` file next to it. `cargo insta review` goes through the trees
/// that are something else, and `INSTA_UPDATE=always cargo test` takes
/// them all.
#[test]
fn a_script_parses_into_the_tree_next_to_it() {
    insta::glob!("../../test_data/new_compiler", "**/*.gek", |path| {
        let text = fs::read_to_string(path).expect("failed to read the script");

        // The tests of the formatter and of the type checker pass over a
        // fixture that doesn't parse, so every one of them has to.
        let diagnostics = parse_str(&text).1;
        if !diagnostics.is_empty() {
            let lines = LineIndex::new(&text);
            let line = |x: &Diagnostic| lines.pos_at(x.offset).line + 1;
            let errors = diagnostics.iter().map(|x| format!("{}: {}", line(x), x.msg));
            panic!("{path:?} doesn't parse:\n{}", errors.collect::<Vec<_>>().join("\n"));
        }

        let name = path.file_stem().and_then(|x| x.to_str()).expect("invalid file name");
        insta::with_settings!({
            snapshot_path => path.parent().expect("a script is in a folder"),
            prepend_module_to_snapshot => false,
            // The one that `glob!` has for the file, which the path is
            // in place of.
            snapshot_suffix => "",
            omit_expression => true,
        }, {
            insta::assert_snapshot!(name, generate_ast(&text));
        });
    });
}

/// What the parser makes of every script of `test_data/errors`, none of
/// which parses, is in the `.snap` file next to it: its errors, each with
/// its line and column and with what it covers, and its tree after them.
/// The tree is what every feature has of a file that is being typed, so
/// what an error takes with it shows here.
#[test]
fn a_broken_script_parses_into_the_errors_and_the_tree_next_to_it() {
    insta::glob!("../../test_data/errors", "**/*.gek", |path| {
        let text = fs::read_to_string(path).expect("failed to read the script");
        let (script, diagnostics) = parse_str(&text);
        let is_error = |x: &Diagnostic| x.severity == DiagnosticSeverity::Error;
        assert!(diagnostics.iter().any(is_error), "{path:?} parses");

        let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
        assert_eq!(tokens, text, "{path:?}");

        let lines = LineIndex::new(&text);
        let mut snapshot = String::new();
        for x in &diagnostics {
            let pos = lines.pos_at(x.offset);
            let covered = text.chars().skip(x.offset as usize).take(x.len as usize);
            snapshot.push_str(&format!(
                "{}:{}: {:?}: {} {:?}\n",
                pos.line + 1,
                pos.character + 1,
                x.severity,
                x.msg,
                covered.collect::<String>()
            ));
        }
        snapshot.push('\n');
        snapshot.push_str(&script.syntax().tree_string(&text));
        snapshot.push('\n');

        let name = path.file_stem().and_then(|x| x.to_str()).expect("invalid file name");
        insta::with_settings!({
            snapshot_path => path.parent().expect("a script is in a folder"),
            prepend_module_to_snapshot => false,
            snapshot_suffix => "",
            omit_expression => true,
        }, {
            insta::assert_snapshot!(name, snapshot);
        });
    });
}

fn find(node: &Node, kind: NodeKind) -> Option<&Node> {
    if node.kind == kind {
        return Some(node);
    }
    node.children.iter().filter_map(|x| x.node()).find_map(|x| find(x, kind))
}

/// A script for every rule that contains itself only in an error, each
/// nested `n` times.
fn nested_errors(n: usize) -> Vec<String> {
    let stmts = [
        format!("x = f{};", "()".repeat(n)),
        format!("for ({}int a{} in x) {{}}", "[".repeat(n), "]".repeat(n)),
    ];
    stmts.iter().map(|x| in_fn(x)).collect()
}

fn depth(node: &Node) -> usize {
    1 + node.children.iter().filter_map(|x| x.node()).map(|x| depth(x)).max().unwrap_or(0)
}

#[test]
fn a_tree_is_only_so_deep() {
    for text in nested_scripts(Parser::MAX_DEPTH / 4) {
        let (_, diagnostics) = parse_str(&text);
        assert!(diagnostics.is_empty(), "{text}: {diagnostics:?}");
    }

    for text in nested_scripts(10 * Parser::MAX_DEPTH) {
        let start = &text[..40];
        let (script, diagnostics) = parse_str(&text);
        // A rule opens a node or two between two checks, and what is cut
        // off is in a node as well: two more is as deep as any rule gets.
        assert!(depth(script.syntax()) <= Parser::MAX_DEPTH + 2, "{start}");
        assert_eq!(diagnostics.len(), 1, "{start}: {diagnostics:?}");
        assert!(diagnostics[0].msg.contains("nested deeper"), "{start}: {diagnostics:?}");

        let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
        assert_eq!(tokens, text);
    }

    for text in nested_errors(10 * Parser::MAX_DEPTH) {
        let start = &text[..40];
        let (script, diagnostics) = parse_str(&text);
        assert!(depth(script.syntax()) <= Parser::MAX_DEPTH + 2, "{start}");
        assert!(diagnostics.iter().any(|x| x.msg.contains("nested deeper")), "{start}");

        let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
        assert_eq!(tokens, text);
    }
}

#[test]
fn a_tree_that_is_too_deep_in_a_string_skips_the_rest_of_the_file() {
    // The string ends with its line, and what is skipped doesn't.
    let nested = "(".repeat(10 * Parser::MAX_DEPTH);
    let text = format!("name a; fn () {{ x = \"${{{nested}\n y = ;\n }}");
    let (script, diagnostics) = parse_str(&text);

    let skipped = script.syntax().leaves().find(|x| x.text(&text) == "y").expect("no `y`");
    assert_eq!(skipped.parent().expect("no parent").kind, NodeKind::ERROR);
    let messages = diagnostics.iter().map(|x| x.msg.as_str()).collect::<Vec<_>>();
    assert_eq!(messages.len(), 2, "{messages:?}");
    assert!(messages.iter().any(|x| x.contains("nested deeper")), "{messages:?}");
    assert!(messages.iter().any(|x| x.contains("a string can't span lines")), "{messages:?}");

    let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
    assert_eq!(tokens, text);
}

fn messages(text: &str) -> Vec<String> {
    parse_str(text).1.into_iter().map(|x| x.msg).collect()
}

/// What each syntax error covers of the text.
fn covered(text: &str) -> Vec<String> {
    let cover = |x: Diagnostic| text.chars().skip(x.offset as usize).take(x.len as usize);
    parse_str(text).1.into_iter().map(|x| cover(x).collect()).collect()
}

#[test]
fn an_error_for_a_token_covers_the_token() {
    assert_eq!(covered("name a; garbage fn () {}"), ["garbage"]);
    assert_eq!(covered("name a; fn   helper() {}"), ["helper"]);
    assert_eq!(covered("name a; fn () { x = // c\n ]; }"), ["]"]);
    assert_eq!(covered("name a; fn () { int   5; }"), ["5"]);
    assert_eq!(covered("name a; fn () { for ([int k,   +] in a) {} }"), ["+"]);
    // Offsets count characters.
    assert_eq!(covered("name a; // привет\n  привет fn () {}"), ["привет"]);
}

#[test]
fn an_error_for_what_is_missing_is_where_it_would_be() {
    assert_eq!(covered("name a; fn () { x = 1   }"), [" "]);
    assert_eq!(covered("name a; fn () { x = (1; }"), [";"]);
    assert_eq!(covered("name a; fn () { fn   (int x) {}; }"), [" "]);

    // The end of the file has no token to cover.
    let text = "name a; fn () { x = ";
    let end = text.trim_end().len() as u32;
    assert!(parse_str(text).1.iter().all(|x| x.offset >= end && x.len == 1));

    // That is after the last token, whatever follows it: the operand of
    // an operator that ends a line is missing on that line.
    assert_eq!(covered("name a; fn () { x = 1 +\n if (c) {} }"), ["\n", "\n"]);
    assert_eq!(covered("name a; fn () { if (c) // d\n x = 1; }"), [" "]);
    assert_eq!(covered("name a; fn () { x = (1 +  ); }"), [" "]);
    assert_eq!(covered("name a; fn () { foo(1,  , 2); }"), [" "]);
    // A token that no rule takes is what doesn't belong, wherever the
    // last token before it is.
    assert_eq!(covered("name a; fn () { x = 1;\n\n else {} }"), ["else"]);
    assert_eq!(covered("name a; fn () { if (a) foo(); else bar(); }")[1..], ["else"]);
    assert_eq!(covered("name a; fn () { foo(fn () { ) }); }"), [")"]);
    assert_eq!(covered("name a; fn () { x = 1; , y = 2; }"), [","]);
    assert_eq!(covered("name a; fn () { match (x) {\n -> {} } }")[0], "->");
    assert_eq!(covered("name a; fn () { int name; }"), [" ", " ", "name"]);
    // And the end of a string is the end of its line, where the errors
    // of what the string has open are.
    assert_eq!(covered("name a; fn () { x = \"v: ${b +\n foo(); }"), ["\n"; 5]);
    assert_eq!(covered("name a; fn () { x = \"v: ${f(\n foo(); }"), ["\n"; 5]);
}

#[test]
fn a_function_outside_of_a_block_has_no_name() {
    assert_eq!(messages("name a; fn (int x) {} GameMode {}"), [""; 0]);
    // The rest of the function and of the script still parses.
    assert_eq!(messages("name a; fn foo(int x) { x = 1; } GameMode {}"), ["parsing error: a \
                                                                           function outside of \
                                                                           a block can't have a \
                                                                           name"]);
}

#[test]
fn a_function_in_a_block_is_a_statement_with_a_name() {
    assert_eq!(messages("name a; fn () { fn foo(int x) {}; foo(1); }"), [""; 0]);
    assert_eq!(messages("name a; fn () { fn foo(int x) {} foo(1); }"), [
        "parsing error: expected ';'"
    ]);
    assert_eq!(messages("name a; fn () { fn (int x) {}; foo(1); }"), [
        "parsing error: expected the name of the function"
    ]);
}

/// The errors of the items of a script, without what all of them start
/// with.
fn item_errors(items: &str) -> Vec<String> {
    let errors = messages(&format!("name a; {items}")).into_iter();
    errors.map(|x| x.trim_start_matches("parsing error: ").to_string()).collect()
}

/// The errors of the statements of a function.
fn stmt_errors(stmts: &str) -> Vec<String> {
    item_errors(&format!("fn () {{ {stmts} }}"))
}

const NO_ITEM: &str =
    "expected a variable declaration, a block type (GameMode, MenuMode, ...) or 'fn'";

#[test]
fn numbers_and_null_are_literals() {
    assert_eq!(stmt_errors("int a = 0xFF + 0b101 + 1e5; ref r = null; r = NULL;"), [""; 0]);
    // And no names.
    assert_eq!(stmt_errors("int null;"), ["expected an identifier"]);
}

#[test]
fn bool_is_a_type() {
    let items = "bool g; fn (bool a) { bool b = true; for (bool c in d) {} }";
    assert_eq!(item_errors(items), [""; 0]);
}

#[test]
fn versions_are_items() {
    let items =
        r#"#version("nvse", 6, 3, 5) #VERSION("JIP LN NVSE", 57) fn () {} #version("nvse", 6)"#;
    assert_eq!(item_errors(items), [""; 0]);
    assert_eq!(item_errors(r#"#version("nvse", 6); fn () {}"#), [NO_ITEM]);
    assert_eq!(item_errors(r#"#version("nvse") fn () {}"#), [
        "expected ','",
        "expected a version number"
    ]);
    assert_eq!(item_errors(r#"#version("nvse", 1, 2, 3, 4) fn () {}"#), ["expected ')'", NO_ITEM]);
    assert_eq!(item_errors(r#"#include("nvse", 1) fn () {}"#), ["expected 'version'"]);

    // Only NVSE has more than one number.
    assert_eq!(item_errors(r#"#version("NVSE", 6, 3) #version("JIP LN NVSE", 57)"#), [""; 0]);
    let items = r#"#version("JIP LN NVSE", 57, 30) fn () {}"#;
    assert_eq!(item_errors(items), ["the version of a plugin is one number"]);
    assert_eq!(covered(&format!("name a; {items}")), ["30"]);
    assert!(!stmt_errors(r#"#version("nvse", 6)"#).is_empty());

    // The name of a plugin is all there, and nothing else.
    assert_eq!(item_errors(r#"#version("", 6)"#), ["expected the name of a plugin"]);
    let items = r#"#version("nv${x}se", 6)"#;
    assert_eq!(item_errors(items), ["the name of a plugin can't have an interpolation"]);
    assert_eq!(covered(&format!("name a; {items}")), [r#""nv${x}se""#]);
}

#[test]
fn the_text_of_a_script_starts_with_name() {
    let before = |what: &str| {
        format!(
            "parsing error: 'name' has to be the first thing in a script, and {what} is before \
             it: xNVSE takes a text that starts with anything else for a script in the old syntax"
        )
    };
    for (start, what) in [
        ("// A header.\n", "a comment"),
        ("\n", "whitespace"),
        (" ", "whitespace"),
        ("\t// A header.\n ", "a comment"),
        ("\u{feff}", "a byte order mark"),
        ("\u{feff}// A header.\n", "a byte order mark"),
    ] {
        let text = format!("{start}name a; fn () {{}}");
        assert_eq!(messages(&text), [before(what)], "{text:?}");
        // A space has nothing to show an error on.
        assert_eq!(covered(&text), ["name"], "{text:?}");
        // Nothing of the text is lost.
        let (script, _) = parse_str(&text);
        let tokens = script.syntax().leaves().map(|x| x.text(&text)).collect::<String>();
        assert_eq!(tokens, text);
    }
    // NVSE has no block comments, and that is not all.
    assert_eq!(messages("/* A header. */ name a; fn () {}"), [
        "parsing error: block comments are not supported, use '//'".to_string(),
        before("a comment")
    ]);

    // xNVSE takes it in any case.
    for text in ["name a; fn () {}", "Name a; fn () {}", "NAME a; fn () {}"] {
        assert_eq!(messages(text), [""; 0], "{text}");
    }
    // A script without it has the error of that.
    assert_eq!(messages("// A header.\nfn () {}")[0], "parsing error: expected 'name'");
    assert!(!messages("// A header.\nfn () {}").iter().any(|x| x.contains("first thing")));
    // Only the start of a text has a byte order mark.
    assert_eq!(covered("name a;\u{feff} fn () {}"), ["\u{feff}"]);
}

#[test]
fn keywords_of_one_place_are_names_in_every_other_one() {
    assert_eq!(messages("name OnSell; fn () {}"), [""; 0]);
    let stmts = "int GameMode = 1; GameMode = MenuMode(1012) + version.Function; fn OnHit() {};";
    assert_eq!(stmt_errors(stmts), [""; 0]);
    assert_eq!(item_errors("int OnHit, version; fn (int Function) {}"), [""; 0]);

    // They are identifiers in the tree.
    let (script, _) = parse_str("name a; fn () { GameMode = version; }");
    assert!(!script.syntax().leaves().any(|x| x.kind.is_contextual()));
    // And what they are where they are that.
    let (script, _) = parse_str("name a; #version(\"nvse\", 6) GameMode {}");
    let kinds = script.syntax().leaves().map(|x| x.kind).collect::<Vec<_>>();
    assert!(kinds.contains(&TokenKind::VERSION_KW) && kinds.contains(&TokenKind::BLOCK_TYPE));

    // NVSE once had `export`.
    assert_eq!(stmt_errors("int export = 1; export += 1;"), [""; 0]);
    assert_eq!(item_errors("export int x;"), [NO_ITEM]);
}

#[test]
fn declarations_have_an_initializer_for_each_name() {
    assert_eq!(stmt_errors("int a = 1, b = 2; int c, d = 3, e;"), [""; 0]);
    assert_eq!(stmt_errors("int a, ;"), ["expected an identifier"]);
    assert_eq!(item_errors("int a, b;"), [""; 0]);
    // A variable of the script, a parameter and a loop variable have
    // none.
    assert_eq!(
        item_errors("int a = 1, b, c = 2;"),
        ["a variable of the script can't have an initializer"; 2]
    );
    assert_eq!(item_errors("fn (int a = 1, int b) {}"), ["a parameter can't have a default value"]);
    assert_eq!(stmt_errors("for ([int k = 1, int v] in a) {}"), [
        "a variable of a 'for ... in' can't have an initializer"
    ]);
}

#[test]
fn blocks_have_a_parameter_after_two_colons() {
    let items = "MenuMode::1012 {} OnHitWith::SomeWeapon {} menumode {} Function {} Unused2 {}";
    assert_eq!(item_errors(items), [""; 0]);
    assert_eq!(item_errors("MenuMode:1012 {}"), ["expected '::' before the parameter of a block"]);
    assert_eq!(item_errors("MenuMode 1012 {}"), ["expected '{'", NO_ITEM]);
    // A number or a name, and no other expression.
    assert_eq!(item_errors("MenuMode::(1012) {}")[0], "expected a number or a name");
    assert_eq!(item_errors("OnHitWith::\"a\" {}")[0], "expected a number or a name");
    assert_eq!(item_errors("MenuMode:: {}"), ["expected a number or a name"]);
}

#[test]
fn blocks_have_the_parameter_of_their_type() {
    assert_eq!(item_errors("GameMode::1 {}"), ["'GameMode' takes no parameter"]);
    assert_eq!(item_errors("onload::player {}"), ["'onload' takes no parameter"]);
    assert_eq!(item_errors("MenuMode::player {}"), ["expected a number"]);
    assert_eq!(item_errors("MenuMode::1.5 {}"), ["expected a whole number"]);
    assert_eq!(item_errors("OnActivate::1 {}"), ["expected a name"]);
    assert_eq!(item_errors("OnActorEquip {}"), ["'OnActorEquip' needs a parameter"]);
    assert_eq!(item_errors("OnActorEquip::SomeItem {} OnActivate {}"), [""; 0]);

    assert_eq!(covered("name a; GameMode::1 {}"), ["1"]);
    assert_eq!(covered("name a; OnPackageDone {}"), ["OnPackageDone"]);
}

#[test]
fn every_block_type_takes_what_the_compiler_does() {
    // What xNVSE's compiler says to each of them without a parameter, with
    // a number and with a name.
    let none = [
        "GameMode",
        "OnClose",
        "OnCombatEnd",
        "OnFire",
        "OnGrab",
        "OnLoad",
        "OnNPCActivate",
        "OnOpen",
        "OnRelease",
        "OnReset",
        "ScriptEffectFinish",
        "ScriptEffectStart",
        "ScriptEffectUpdate",
        "Unused2",
    ];
    let number = ["Function", "MenuMode", "OnDestructionStageChange"];
    let optional = [
        "OnActivate",
        "OnAdd",
        "OnDeath",
        "OnDrop",
        "OnEquip",
        "OnHit",
        "OnHitWith",
        "OnMagicEffectHit",
        "OnMurder",
        "OnSell",
        "OnStartCombat",
        "OnTrigger",
        "OnTriggerEnter",
        "OnTriggerLeave",
        "OnUnequip",
        "SayToDone",
    ];
    let required =
        ["OnActorEquip", "OnActorUnequip", "OnPackageChange", "OnPackageDone", "OnPackageStart"];
    assert_eq!(none.len() + number.len() + optional.len() + required.len(), BLOCK_TYPES.len());

    let errors = |block: &str, param: &str| item_errors(&format!("{block}{param} {{}}"));
    for block in none {
        let no_parameter = format!("'{block}' takes no parameter");
        assert_eq!(errors(block, ""), [""; 0], "{block}");
        assert_eq!(errors(block, "::1"), [no_parameter.as_str()], "{block}");
        assert_eq!(errors(block, "::player"), [no_parameter.as_str()], "{block}");
    }
    for block in number {
        assert_eq!(errors(block, ""), [""; 0], "{block}");
        assert_eq!(errors(block, "::1"), [""; 0], "{block}");
        assert_eq!(errors(block, "::player"), ["expected a number"], "{block}");
    }
    for block in optional {
        assert_eq!(errors(block, ""), [""; 0], "{block}");
        assert_eq!(errors(block, "::1"), ["expected a name"], "{block}");
        assert_eq!(errors(block, "::player"), [""; 0], "{block}");
    }
    for block in required {
        assert_eq!(errors(block, ""), [format!("'{block}' needs a parameter")], "{block}");
        assert_eq!(errors(block, "::1"), ["expected a name"], "{block}");
        assert_eq!(errors(block, "::player"), [""; 0], "{block}");
    }

    // `null` is the number 0.
    assert_eq!(errors("MenuMode", "::null"), [""; 0]);
    assert_eq!(errors("OnActivate", "::null"), ["expected a name"]);
    assert_eq!(errors("GameMode", "::null"), ["'GameMode' takes no parameter"]);
}

#[test]
fn match_arms_are_values_bindings_and_a_default() {
    let arms =
        "1 -> {} -1 -> {} \"a\" -> {} y -> {} (y + 1) -> {} [1, 2] -> {} n: n > 3 -> {} _ -> {}";
    assert_eq!(stmt_errors(&format!("match (x) {{ {arms} }}")), [""; 0]);

    // A name is all of a value.
    let rest = "expected '->': a value that starts with a name goes in parentheses";
    assert_eq!(stmt_errors("match (x) { y + 1 -> {} 2 -> {} }"), [rest]);
    assert_eq!(stmt_errors("match (x) { f(y) -> {} y.z -> {} }"), [rest, rest]);
    assert_eq!(covered("name a; fn () { match (x) { y + 1 -> {} } }"), ["+"]);
    // Whatever goes on with an expression after a name does that.
    for more in ["++", "--", "[0]", " ? 1 : 2", " ?: 2", ".z", "(1)", " :: 1", " in [1]", " = 1"] {
        assert_eq!(stmt_errors(&format!("match (x) {{ y{more} -> {{}} 2 -> {{}} }}")), [rest]);
        assert_eq!(stmt_errors(&format!("match (x) {{ (y{more}) -> {{}} }}")), [""; 0], "{more}");
    }

    assert_eq!(stmt_errors("match (x) { int n -> {} }"), ["expected expression"]);
    assert_eq!(stmt_errors("match (x) { _ -> {} 1 -> {} _ -> {} }"), [
        "a match has one default arm"
    ]);
    assert_eq!(stmt_errors("match (x) {}"), ["expected a match arm"]);
    assert_eq!(stmt_errors("match (x) { 1 -> {}, 2 -> {} }"), ["expected expression"]);
    assert_eq!(stmt_errors("match (x) { 1 -> x = 2; }")[0], "expected '{'");
    assert_eq!(stmt_errors("match (x) { 1 {} 2 -> {} }"), ["expected '->'"]);
    assert_eq!(stmt_errors("match (x) { 1 2 -> {} }"), ["expected '->'"]);
}

#[test]
fn literals_have_a_comma_between_two_items() {
    assert_eq!(stmt_errors("x = [1, 2, 3]; y = {1::2, 3::4}; z = []; z = a in [1, 2];"), [""; 0]);
    assert_eq!(stmt_errors("x = [1 2 3];"), ["expected ','"; 2]);
    assert_eq!(stmt_errors("x = {1::2 3::4};"), ["expected ','"]);
    assert_eq!(covered("name a; fn () { x = [1   2]; }"), [" "]);

    // And none after the last one, which a call and a function take.
    let after = "expected an item after ','";
    assert_eq!(stmt_errors("x = [1, 2,]; y = {1::2,}; z = a in [1,];"), [after; 3]);
    assert_eq!(stmt_errors("foo(1, 2,); fn f(int a, int b,) {};"), [""; 0]);
    assert_eq!(stmt_errors("foo(a b);"), ["expected ','"]);
    // The item after a comma that is missing is whatever starts an
    // expression, and the list goes on with it.
    let items =
        ["b", "1", "null", "!b", "~b", "$b", "#b", "\"s\"", "{1::2}", "fn () {}", "fn () -> 1"];
    for item in items.into_iter().chain(["GameMode", "version"]) {
        assert_eq!(stmt_errors(&format!("foo(a {item}, c); bar();")), ["expected ','"], "{item}");
        assert_eq!(stmt_errors(&format!("x = [a {item}, c]; bar();")), ["expected ','"], "{item}");
    }
    assert_eq!(stmt_errors("fn f(int a int b, int c) {};"), ["expected ','"]);
    // What starts none ends the list.
    assert_eq!(stmt_errors("foo(a ; bar();"), ["expected ')'"]);
    assert_eq!(stmt_errors("x = [a ; bar();"), ["expected ']'"]);

    assert_eq!(stmt_errors("x = {1, 2};"), ["expected '::'"; 2]);
}

#[test]
fn operators_before_an_operand_are_the_ones_of_nvse() {
    assert_eq!(
        stmt_errors("a = -b; a = !b; a = ~b; s = $b; a = #s; c = &b; a = *c; a = - -b;"),
        [""; 0]
    );
    assert_eq!(stmt_errors("++x; --x;"), [
        "'++' goes after its operand",
        "'--' goes after its operand"
    ]);
    assert_eq!(stmt_errors("y = +x;"), ["there is no unary '+'"]);
    assert_eq!(stmt_errors("x++; x--; a.b++; y = x++ + 1;"), [""; 0]);
}

#[test]
fn an_operand_goes_on_as_far_as_nvse_lets_it() {
    assert_eq!(stmt_errors("a.b(c)[0][1]; f(1).g.h(2); (a[0]).b; (f)[0];"), [""; 0]);

    let call = "only a name can be called";
    assert_eq!(stmt_errors("f()(); a[0](1); (f)(1);"), [call; 3]);
    let dot = "a '.' follows a name, a call or parentheses";
    assert_eq!(stmt_errors("a[0].b; \"s\".b; [1].b;"), [dot; 3]);
    assert_eq!(stmt_errors("a[0]++; f()--; (x)++;"), [
        "'++' needs a variable before it",
        "'--' needs a variable before it",
        "'++' needs a variable before it"
    ]);
    // Nothing follows one of them.
    assert!(!stmt_errors("x++ ++;").is_empty());
    assert!(!stmt_errors("x++.y;").is_empty());

    assert_eq!(covered("name a; fn () { f()  (); }"), ["("]);
}

#[test]
fn assignments_are_to_a_variable_a_field_or_an_element() {
    assert_eq!(stmt_errors("a = 1; a.b += 1; a[0] -= 1; a.b[c] = d = 2;"), [""; 0]);
    let target = "invalid assignment target";
    assert_eq!(stmt_errors("1 = x; (a) = 1; f() += 1; a + b = c; a = b + c = d;"), [target; 5]);
    assert_eq!(covered("name a; fn () { f()   += 1; }"), ["+="]);
    // An expression that is missing isn't a target to object to.
    assert_eq!(stmt_errors("= 1;"), ["expected expression"]);
}

#[test]
fn a_for_declares_its_variable_and_has_a_condition() {
    let stmts = "for (int i = 0; i < 3; i++) {} for (int i; i < 3; i++) {} for (int v in a) {} \
                 for ([int k, _] in a) {} for ([_, int v] in a) {} for ([int v] in a) {}";
    assert_eq!(stmt_errors(stmts), [""; 0]);

    let declare = "a 'for' has to declare its variable";
    let condition = "a 'for' needs a condition";
    assert_eq!(stmt_errors("for (i = 0; i < 3; i++) {}"), [declare]);
    assert_eq!(stmt_errors("for (; i < 3; i++) {}"), [declare]);
    assert_eq!(stmt_errors("for (int i = 0;; i++) {}"), [condition]);
    assert_eq!(stmt_errors("for (;;) {}"), [declare, condition]);
    assert_eq!(stmt_errors("for (int i = 0, j = 1; i < 3; i++) {}"), [
        "a 'for' declares one variable"
    ]);
    assert_eq!(covered("name a; fn () { for (i = 0; i < 3; i++) {} }"), ["i"]);
}

#[test]
fn a_for_in_has_a_variable_or_a_key_and_a_value() {
    assert_eq!(stmt_errors("for ([int k, int v, int w] in a) {}"), [
        "a pattern has a key and a value at most"
    ]);
    assert_eq!(stmt_errors("for ([[int k], int v] in a) {}"), ["a pattern can't hold another one"]);
    assert_eq!(stmt_errors("for ([int k,] in a) {}"), ["expected a type"]);
    assert_eq!(stmt_errors("for (v in a) {}"), ["expected a type"]);
    assert_eq!(stmt_errors("for ([k, int v] in a) {}"), ["expected a type"]);
}

#[test]
fn strings_end_on_their_line() {
    let quote = ["expected '\"'", "expected ';'"];
    assert_eq!(stmt_errors("x = \"abc;\n y = 1;"), quote);
    // The quote of the next line is of another string.
    assert_eq!(stmt_errors("x = \"abc\n\"def\";"), quote);
    // An interpolation over lines has more errors than this one, which
    // is the first of them.
    assert_eq!(stmt_errors("x = \"a${b +\n c}d\";")[0], "a string can't span lines");
    assert_eq!(stmt_errors(r#"x = "a\tb\\c\n\"";"#), [
        r#"invalid escape sequence, there are only \\, \n and \""#
    ]);
    assert_eq!(covered(r#"name a; fn () { x = "a\tb"; }"#), [r"\t"]);
}

#[test]
fn what_is_open_in_a_string_ends_on_its_line() {
    // The errors of an interpolation that is still being typed.
    let open = ["a string can't span lines", "expected '}'", "expected '\"'", "expected ';'"];

    // The code after it is what it was without it: the `}` of the next
    // line closes the block, and the `else` is one.
    let text = "name a; fn () { if (a) { x = \"v: ${b\n } else { y = 1; } }";
    let (script, diagnostics) = parse_str(text);
    assert_eq!(diagnostics.len(), open.len(), "{diagnostics:?}");
    let kinds = script.syntax().leaves().map(|x| x.kind).collect::<Vec<_>>();
    assert!(kinds.contains(&TokenKind::ELSE_KW));
    let condition = find(script.syntax(), NodeKind::IF_STMT).expect("no `if`");
    assert_eq!(condition.end() as usize, text.len() - 2);

    assert_eq!(stmt_errors("x = \"v: ${b\n"), open);
    // An expression in it doesn't go on with the next line either.
    let errors = stmt_errors("x = \"v: ${b +\n foo();");
    assert!(errors.iter().any(|x| x == "expected expression"), "{errors:?}");
    assert_eq!(errors.len(), 1 + open.len(), "{errors:?}");
    // Nor does what is open in the expression: the next line has its
    // own errors, and no other ones.
    let nested = "x = \"${ f(\"a${ [b\n";
    let errors = stmt_errors(&format!("{nested} foo(1);"));
    assert!(!errors.iter().any(|x| x == "expected ','"), "{errors:?}");
    let more = stmt_errors(&format!("{nested} foo(1 2);"));
    assert_eq!(more.len(), errors.len() + 1, "{more:?}");
    assert!(more.iter().any(|x| x == "expected ','"), "{more:?}");
}

#[test]
fn an_interpolation_has_no_brace() {
    let brace = "an interpolation can't have a '{', it ends at the next '}'";
    assert_eq!(stmt_errors("x = \"a${ {1::2}[1] }b\";"), [brace]);
    assert_eq!(stmt_errors("x = \"${ call(fn () { return 1; }) }\";"), [brace]);
    assert_eq!(covered("name a; fn () { x = \"${ {1::2}[1] }\"; }"), ["{"]);
    // A string in an interpolation has its own text and interpolations.
    assert_eq!(stmt_errors("x = \"a${ f(\"{\") }b{c}\" + \"${ \"${y}\" }}\";"), [""; 0]);
}

/// What each warning of a script covers. They are all that the script
/// has, and each is of a crash of the compiler.
fn script_crashes(text: &str) -> Vec<String> {
    let cover = |x: Diagnostic| {
        assert_eq!(x.severity, DiagnosticSeverity::Warning, "{}", x.msg);
        assert!(x.msg.starts_with("xNVSE's compiler crashes on "), "{}", x.msg);
        text.chars().skip(x.offset as usize).take(x.len as usize).collect()
    };
    parse_str(text).1.into_iter().map(cover).collect()
}

/// [`script_crashes`] of the statements of a function.
fn crashes(stmts: &str) -> Vec<String> {
    script_crashes(&in_fn(stmts))
}

#[test]
fn what_the_compiler_crashes_on_is_a_warning() {
    assert_eq!(crashes("for (int i = 0; i < 3;) {}"), ["for"]);
    assert_eq!(crashes("for (int i = 0; i < 3; i++) {} for (int v in a) {}"), [""; 0]);

    assert_eq!(crashes("match (x) { _ -> {} }"), ["match"]);
    assert_eq!(crashes("match (x) { 1 -> {} _ -> {} }"), [""; 0]);
    assert_eq!(crashes("match (y) { 1 -> {} }"), [""; 0]);

    assert_eq!(crashes("ShowMessage(msg, x); showmessage(msg, y, z, 5);"), ["x", "y"]);
    // It is a call like any other where it doesn't start a statement.
    let stmts = "ShowMessage(msg); ShowMessage(msg, 5); (ShowMessage(msg, x)); r = \
                 ShowMessage(msg, x); return ShowMessage(msg, x);";
    assert_eq!(crashes(stmts), [""; 0]);

    assert_eq!(crashes("x = 0b; x = 0bF0 + 0x; x = 3b;"), ["0b", "0bF0", "0x", "3b"]);
    assert_eq!(crashes("x = 0b1 + 0x1 + 0b01;"), [""; 0]);

    // A number of another base is read into 64 bits, one of which is its
    // sign, and a decimal one into a `double`.
    let ones = |n: usize| "1".repeat(n);
    let stmts = format!("x = 0x8000000000000000 + 0xFFFFFFFFFFFFFFFFFFFF + 0b{};", ones(64));
    assert_eq!(crashes(&stmts).len(), 3);
    assert_eq!(crashes(&format!("x = 3b{} + 0b{}a;", ones(64), ones(70))).len(), 2);
    let nines = "9".repeat(400);
    assert_eq!(crashes("x = 1e309 + 1e999;"), ["1e309", "1e999"]);
    assert_eq!(crashes(&format!("x = {nines} + {nines}.5;")).len(), 2);
    // Wherever it is.
    assert_eq!(script_crashes("name a; #version(\"nvse\", 0x8000000000000000) fn () {}").len(), 1);
    assert_eq!(script_crashes("name a; MenuMode::0x8000000000000000 {}").len(), 1);
    // The zeros before a number are none of its bits.
    assert_eq!(crashes(&format!("x = 0x{}1 + {}1;", "0".repeat(60), "0".repeat(400))), [""; 0]);
    assert_eq!(crashes("x = 1.5e308 + 0.5;"), [""; 0]);

    assert_eq!(crashes("b = x in []; b = x not in [ ];"), ["[]", "[ ]"]);
    // A list in parentheses is an array, which nothing is in when it is
    // empty.
    assert_eq!(crashes("b = x in ([]); b = x in [1]; b = x == [];"), [""; 0]);
}

#[test]
fn a_number_that_crashes_the_compiler_says_why() {
    let why = |stmts: &str| {
        let (_, diagnostics) = parse_str(&in_fn(stmts));
        let said = diagnostics.into_iter().map(|x| {
            assert_eq!(x.severity, DiagnosticSeverity::Warning, "{}", x.msg);
            let why = x.msg.strip_prefix("xNVSE's compiler crashes on ");
            why.unwrap_or_else(|| panic!("{}", x.msg)).to_string()
        });
        said.collect::<Vec<_>>()
    };
    let ones = "1".repeat(64);

    // It has no digit of its base to read.
    assert_eq!(why("x = 0x;"), ["a number without a hex digit after '0x'"]);
    assert_eq!(why("x = 0b + 0bF0;"), ["a number without a binary digit after '0b'"; 2]);
    assert_eq!(why("x = 3b;"), ["a number without a binary digit after '3b'"]);
    // Or more of them than there is room for.
    assert_eq!(why("x = 0x8000000000000000;"), ["a hex number of 64 bits or more"]);
    assert_eq!(why("x = 0xFFFFFFFFFFFFFFFFFFFF;"), ["a hex number of 64 bits or more"]);
    assert_eq!(
        why(&format!("x = 0b{ones} + 3b{ones};")),
        ["a binary number of 64 bits or more"; 2]
    );
    assert_eq!(why("x = 1e309;"), ["a number that is more than a 'double' holds"]);
}

#[test]
fn a_block_that_is_no_function_returns_no_value() {
    let in_block = |stmts: &str| script_crashes(&format!("name a; GameMode {{ {stmts} }}"));
    assert_eq!(in_block("return 1;"), ["1"]);
    assert_eq!(in_block("if (x) { return x + 1; } while (x) { return (\"a\"); }"), [
        "x + 1", "(\"a\")"
    ]);
    assert_eq!(in_block("return; if (x) { return; }"), [""; 0]);
    // A function in the block returns for itself.
    let stmts = "ref f = fn () { return 1; }; fn g() { return 2; }; call(fn () { return 3; });";
    assert_eq!(in_block(stmts), [""; 0]);
    assert_eq!(in_block("ref f = fn () { return 1; }; return f();"), ["f()"]);
    // And the function of a script is one.
    assert_eq!(crashes("return 1; if (x) { return 2; }"), [""; 0]);

    let said = parse_str("name a; MenuMode::1 { return 1; }").1;
    assert_eq!(
        said[0].msg,
        "xNVSE's compiler crashes on a 'return' with a value outside of a function: 'MenuMode' \
         has none to return, and 'return;' leaves it"
    );
}

#[test]
fn a_binary_number_has_its_prefix_in_lower_case() {
    let warnings = |stmts: &str| {
        let (_, diagnostics) = parse_str(&in_fn(stmts));
        diagnostics.into_iter().map(|x| (x.severity, x.msg)).collect::<Vec<_>>()
    };

    let msg = "'0B101' is the number 0: a binary number starts with '0b', in lower case";
    assert_eq!(warnings("x = 0B101;"), [(DiagnosticSeverity::Warning, msg.into())]);
    assert_eq!(warnings("x = 0b101 + 0x0B1 + 0xAbC + 007 + 1.5;"), []);
}

#[test]
fn a_number_is_as_far_as_the_compiler_reads_it() {
    let read = |stmts: &str| {
        let (_, diagnostics) = parse_str(&in_fn(stmts));
        let said = diagnostics.into_iter().map(|x| {
            assert_eq!(x.severity, DiagnosticSeverity::Warning, "{}", x.msg);
            let rest = ": the compiler reads no more of it";
            x.msg.strip_suffix(rest).unwrap_or_else(|| panic!("{}", x.msg)).to_string()
        });
        said.collect::<Vec<_>>()
    };

    // The hex digits that a number of any base takes are no part of a
    // decimal one, and an exponent has no sign.
    assert_eq!(read("x = 2ab;"), ["'2ab' is the number 2"]);
    assert_eq!(read("x = 1e-5 + 12e;"), ["'1e' is the number 1", "'12e' is the number 12"]);
    assert_eq!(read("x = 1.5e;"), ["'1.5e' is the number 1.5"]);
    // A binary number is its own digits after the `b`, whatever else it
    // has, and `x` is for hex after a 0.
    assert_eq!(read("x = 0b1a + 3b1;"), ["'0b1a' is the number 1", "'3b1' is the number 1"]);
    assert_eq!(read("x = 1x5 + 0B1F;"), ["'1x5' is the number 1", "'0B1F' is the number 0"]);

    // An exponent is one with digits, and an `f` says what a number is
    // anyway.
    assert_eq!(read("x = 1e5 + 1.5e3 + 1.5f + 2F + 0x1e;"), [""; 0]);
}

#[test]
fn the_compiler_rejects_before_it_crashes() {
    // Each of these is an error, and nothing else.
    for stmts in [
        "for (i = 0; i < 3;) {}",
        "for (int i = 0;;) {}",
        "for (int i = 0; i < 3;",
        "match (x) { _ -> {} _ -> {} }",
        "match (x) { _ -> {",
        "ShowMessage(\"text\", x);",
        "ShowMessage(msg, 1.5, x);",
        // An error doesn't have to leave a node of its own.
        "for (int i = 0, j = 0; i < 3;) {}",
        "for (int i = 0; i < 3;) { x = ; }",
        "match x { _ -> {} }",
        "match (x) { _ -> { x = \"a\\q\"; } }",
        "ShowMessage(msg x);",
        "ShowMessage(msg, x)",
        "b = x in [;",
    ] {
        let (_, diagnostics) = parse_str(&in_fn(stmts));
        assert!(!diagnostics.is_empty(), "{stmts}");
        let is_error = |x: &Diagnostic| x.severity == DiagnosticSeverity::Error;
        assert!(diagnostics.iter().all(is_error), "{stmts}: {diagnostics:?}");
    }
}

#[test]
fn a_show_message_statement_has_its_own_arguments() {
    let stmts =
        "ShowMessage(msg); ShowMessage(msg, 5); ShowMessage(msg, 0x10); showmessage(msg, null);";
    assert_eq!(stmt_errors(stmts), [""; 0]);

    let message = "expected the name of a message";
    let stmts = "ShowMessage(); ShowMessage(\"text\"); ShowMessage(5);";
    assert_eq!(stmt_errors(stmts), [message; 3]);
    assert_eq!(stmt_errors("ShowMessage(msg, 5.5);"), [
        "the duration of a message is a whole number"
    ]);
    assert_eq!(
        stmt_errors("ShowMessage(msg, 5, x); ShowMessage(msg, 5, 6);"),
        ["the duration of a message is its last argument"; 2]
    );
    let stmts = "ShowMessage(msg, 1 + 2); ShowMessage(msg, -5); ShowMessage(msg, \"a\"); \
                 ShowMessage(msg, true);";
    assert_eq!(stmt_errors(stmts), ["expected a name or a whole number"; 4]);
    assert_eq!(
        stmt_errors("ShowMessage(msg,); ShowMessage(msg, 5,);"),
        ["expected an argument after ','"; 2]
    );
    assert_eq!(covered("name a; fn () { ShowMessage(msg, 1 + 2); }"), ["1 + 2"]);
    // What doesn't parse has the error of the parser, and no other.
    assert_eq!(stmt_errors("ShowMessage(msg, 5; x = 1;"), ["expected ')'"]);

    // Nothing else starts a statement with its name.
    let call = "a statement that starts with 'ShowMessage' is a call of it, and nothing else";
    let stmts = "ShowMessage = 2; ShowMessage; ShowMessage(msg) + 1; ShowMessage(msg).x;";
    assert_eq!(stmt_errors(stmts), [call; 4]);
    // Not even a call of what it has.
    assert_eq!(stmt_errors("ShowMessage.Show(msg); ShowMessage[0](msg);")[0], call);
    assert_eq!(stmt_errors("ShowMessage.Show(msg);"), [call]);
    // And anything else can have it.
    let stmts = "int ShowMessage = 1; x = ShowMessage; (ShowMessage(1 + 2, \"a\",)); \
                 player.ShowMessage(1.5);";
    assert_eq!(stmt_errors(stmts), [""; 0]);
}

#[test]
fn block_comments_are_errors_and_comments() {
    let text = "name a; /* 1 */ fn () { x = /* 2\n */ 1; }";
    assert_eq!(messages(text), ["parsing error: block comments are not supported, use '//'"; 2]);
    assert_eq!(covered(text), ["/*", "/*"]);

    let (script, _) = parse_str(text);
    assert!(find(script.syntax(), NodeKind::ERROR).is_none());
}

#[test]
fn an_error_leaves_what_closes_the_rule_around_it() {
    // The review's case: nothing after it is lost.
    let (script, _) = parse_str("name a; fn () { if (c) { int x = } y = 1; } fn () {}");
    let kinds = [NodeKind::IF_STMT, NodeKind::VAR_DECL_STMT, NodeKind::EXPR_STMT];
    assert!(kinds.iter().all(|x| find(script.syntax(), *x).is_some()));
    assert_eq!(stmt_errors("if (c) { int x = } y = 1;"), ["expected expression", "expected ';'"]);

    assert_eq!(stmt_errors("foo(1, , 2); bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("x = (1 + ); bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("x = [1, ]; bar();"), ["expected an item after ','"]);
    assert_eq!(stmt_errors("int ; bar();"), ["expected an identifier"]);
    assert_eq!(stmt_errors("x = a. ; bar();"), ["expected an identifier"]);
    // The next statement is one.
    assert_eq!(stmt_errors("x = \n if (c) {} bar();"), ["expected expression", "expected ';'"]);
    assert_eq!(stmt_errors("int \n while (c) {} bar();"), [
        "expected an identifier",
        "expected ';'"
    ]);
}

#[test]
fn a_token_that_nothing_waits_for_is_skipped() {
    assert_eq!(stmt_errors("x = ]; bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("x = ); bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("foo(]); bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("int 5; bar();"), ["expected an identifier"]);
    assert_eq!(stmt_errors(") bar();"), ["expected expression"]);
}

#[test]
fn what_closes_nothing_that_is_open_is_skipped() {
    // A list that is closed isn't waiting for a `]` or a `)` anymore.
    assert_eq!(stmt_errors("x = [1]; y = ]; bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("x = (1); y = ); bar();"), ["expected expression"]);
    assert_eq!(stmt_errors("x = [[1], 2]; y = ]; bar();"), ["expected expression"]);
    assert_eq!(covered("name a; fn () { x = [1]; y = ]; bar(); }"), ["]"]);

    // And neither is a block: a variable of the script is in none.
    let initializer = "a variable of the script can't have an initializer";
    for before in ["", "GameMode {} ", "GameMode { if (c) { x = {1::2}; } } "] {
        let items = format!("{before}int x = }}; fn () {{}}");
        assert_eq!(item_errors(&items), [initializer, "expected expression"], "{before}");
        assert_eq!(covered(&format!("name a; {items}")), ["=", "}"], "{before}");
        let (script, _) = parse_str(&format!("name a; {items}"));
        assert!(find(script.syntax(), NodeKind::FN_DECL_ITEM).is_some(), "{before}");
    }
}

#[test]
fn an_error_leaves_the_arrow_of_a_match_arm() {
    for arm in ["1 + -> { y = 1; }", "n: -> { y = 1; }", "(1 + ) -> { y = 1; }"] {
        let stmts = format!("match (x) {{ {arm} _ -> {{}} }} bar();");
        assert_eq!(stmt_errors(&stmts), ["expected expression"], "{arm}");

        let (script, _) = parse_str(&in_fn(&stmts));
        let arms = find(script.syntax(), NodeKind::MATCH_STMT).expect("no match");
        let arms = arms.children.iter().filter_map(|x| x.node());
        let arms = arms.filter(|x| x.kind == NodeKind::MATCH_ARM).collect::<Vec<_>>();
        assert_eq!(arms.len(), 2, "{arm}");
        assert!(find(arms[0], NodeKind::BLOCK_STMT).is_some(), "{arm}");
    }
}

#[test]
fn an_error_leaves_the_string_after_it() {
    // The string is the next argument, the next item and the next
    // statement.
    assert_eq!(stmt_errors("foo(a. \"s\"); bar();"), ["expected an identifier", "expected ','"]);
    assert_eq!(stmt_errors("x = [a. \"s\"]; bar();"), ["expected an identifier", "expected ','"]);
    assert_eq!(stmt_errors("int \"s\"; bar();"), ["expected an identifier", "expected ';'"]);
    for stmts in ["foo(a. \"s\"); bar();", "x = [a. \"s\"]; bar();", "int \"s\"; bar();"] {
        let (script, _) = parse_str(&in_fn(stmts));
        let string = find(script.syntax(), NodeKind::STR_EXPR).expect("no string");
        assert_eq!(string.children.len(), 3, "{stmts}");
        assert!(find(script.syntax(), NodeKind::CALL_EXPR).is_some(), "{stmts}");
    }
}

#[test]
fn a_declaration_without_its_type_keeps_its_name() {
    assert_eq!(item_errors("fn (a, int b) {}"), ["expected a type"]);
    assert_eq!(covered("name a; fn (a, int b) {}"), ["a"]);
    let (script, _) = parse_str("name a; fn (a, int b) {}");
    let params = find(script.syntax(), NodeKind::PARAM_LIST).expect("no parameters");
    let names = params.children.iter().filter_map(|x| x.node());
    assert_eq!(names.filter(|x| find(x, NodeKind::NAME).is_some()).count(), 2);

    // What is no type and no name is one error, and one token.
    assert_eq!(item_errors("fn (5, int b) {}"), ["expected a type"]);
}

#[test]
fn a_block_without_its_brace_has_no_statements() {
    assert_eq!(stmt_errors("if (a) a = 2; b = 3;"), ["expected '{'"]);
    assert_eq!(stmt_errors("while (a)\n b = 3;"), ["expected '{'"]);
}

#[test]
fn a_match_without_its_brace_has_no_arms() {
    use NodeKind::{EXPR_STMT, IF_STMT, MATCH_STMT};

    // The statements after it are the ones of the block that it is in,
    // which ends with its own `}`.
    let cases: [(&str, &[NodeKind]); 3] = [
        ("match (x)\n foo();\n bar();", &[MATCH_STMT, EXPR_STMT, EXPR_STMT]),
        ("match (x)\n if (c) { foo(); }\n bar();", &[MATCH_STMT, IF_STMT, EXPR_STMT]),
        ("match (x)", &[MATCH_STMT]),
    ];
    for (stmts, kinds) in cases {
        assert_eq!(stmt_errors(stmts), ["expected '{'"], "{stmts}");

        let text = in_fn(stmts);
        let (script, _) = parse_str(&text);
        let block = find(script.syntax(), NodeKind::BLOCK_STMT).expect("no block");
        let stmt_kinds = block.children.iter().filter_map(|x| x.node()).map(|x| x.kind);
        assert_eq!(stmt_kinds.collect::<Vec<_>>(), kinds, "{stmts}");
        let end = block.last_token().map(|x| (x.kind, x.end() as usize));
        assert_eq!(end, Some((TokenKind::RBRACK, text.len())), "{stmts}");
    }
}

#[test]
fn what_is_no_item_is_one_error() {
    assert_eq!(item_errors("some garbage here; fn () {}"), [NO_ITEM]);
    // With the block that it has.
    assert_eq!(item_errors("garbage { int x; fn () {} } fn () {}"), [NO_ITEM]);
    assert_eq!(item_errors("fn () {} } fn () {}"), [NO_ITEM]);

    // And with no more than that: the item after the block is one.
    let blocks = ["{ int x; }", "{ { int x; } fn () {} }", "{ x = \"${a}\"; }", "{ } }"];
    for block in blocks {
        let text = format!("name a; garbage {block} GameMode {{ foo(); }}");
        let (script, diagnostics) = parse_str(&text);
        assert_eq!(diagnostics.len(), 1, "{block}: {diagnostics:?}");
        let item = find(script.syntax(), NodeKind::BLOCK_TYPE_ITEM).expect("no item");
        assert!(find(item, NodeKind::CALL_EXPR).is_some(), "{block}");
        assert!(find(script.syntax(), NodeKind::FN_DECL_ITEM).is_none(), "{block}");
    }
}

#[test]
fn rules_look_past_the_end_of_the_file() {
    // `for` looks two tokens ahead for an `in`.
    let (_, diagnostics) = parse_str("name a; fn () { for (int");
    assert!(!diagnostics.is_empty());
}

#[test]
fn an_interpolation_ends_at_its_brace() {
    for string in ["\"${a b}\"", "\"${a b + \"c\"} d\"", "\"${a b} ${c}\""] {
        let text = format!("name a; fn () {{ x = {string}; y = 1; }} fn () {{}}");
        let (script, diagnostics) = parse_str(&text);
        let node = find(script.syntax(), NodeKind::STR_EXPR).expect("no string");
        assert_eq!(&text[node.offset as usize..node.end() as usize], string);
        // What the expression is missing, and nothing after it.
        assert_eq!(diagnostics.len(), 1, "{string}: {diagnostics:?}");
    }
}

#[test]
fn an_open_interpolation_leaves_the_statements_after_it() {
    // The lexer ends the interpolation at the `}` of a block.
    for stmts in ["foo(1); if (c) { bar(); }", "if (c) { bar(); } foo(1);"] {
        let text = format!("name a; fn () {{ x = \"${{a\n{stmts} }}");
        let (script, _) = parse_str(&text);
        assert!(find(script.syntax(), NodeKind::IF_STMT).is_some(), "{stmts}");
        let call = find(script.syntax(), NodeKind::CALL_EXPR).expect("no call");
        assert!(find(call, NodeKind::ERROR).is_none(), "{stmts}");
    }
}

#[test]
fn an_interpolation_without_its_expression_ends_at_its_brace() {
    use NodeKind::{EXPR_STMT, IF_STMT};

    // The review's cases: the next `}` is the one of a block, and no `;`
    // comes before it.
    let cases: [(&str, &[&str], &[NodeKind]); 6] = [
        (r#"if (c) { Print("${}") } y = 1;"#, &["expected expression", "expected ';'"], &[
            IF_STMT, EXPR_STMT,
        ]),
        (r#"if (c) { Print("${a.}") } y = 1;"#, &["expected an identifier", "expected ';'"], &[
            IF_STMT, EXPR_STMT,
        ]),
        (r#"if (c) { Print("${a +}") } y = 1;"#, &["expected expression", "expected ';'"], &[
            IF_STMT, EXPR_STMT,
        ]),
        (
            r#"if (c) { Print("${f(}") } y = 1;"#,
            &["expected expression", "expected ')'", "expected ';'"],
            &[IF_STMT, EXPR_STMT],
        ),
        (r#"x = {"${}" :: 1}; y = 1;"#, &["expected expression"], &[EXPR_STMT, EXPR_STMT]),
        (r#"if (s == "${}") { y = 1; }"#, &["expected expression"], &[IF_STMT]),
    ];
    for (stmts, errors, kinds) in cases {
        assert_eq!(stmt_errors(stmts), errors, "{stmts}");

        // The block of the function has its statements and its `}`.
        let text = in_fn(stmts);
        let (script, _) = parse_str(&text);
        let block = find(script.syntax(), NodeKind::BLOCK_STMT).expect("no block");
        let stmt_kinds = block.children.iter().filter_map(|x| x.node()).map(|x| x.kind);
        assert_eq!(stmt_kinds.collect::<Vec<_>>(), kinds, "{stmts}");
        let end = block.last_token().map(|x| (x.kind, x.end() as usize));
        assert_eq!(end, Some((TokenKind::RBRACK, text.len())), "{stmts}");
    }
}

#[test]
fn an_interpolation_ends_at_the_brace_that_closes_all_in_it() {
    // A `{` is an error of its own, and its `}` is none of the
    // interpolation's.
    let brace = "an interpolation can't have a '{', it ends at the next '}'";
    let cases = [
        ("\"${a {b} c}\"", "{b} c"),
        ("\"${a {b; c} d}\"", "{b; c} d"),
        ("\"${a {{b} c} d} e\"", "{{b} c} d"),
        ("\"${a {b} {c}}\"", "{b} {c}"),
    ];
    for (string, skipped) in cases {
        let text = in_fn(&format!("x = {string}; y = 1;"));
        let (script, _) = parse_str(&text);
        let errors = stmt_errors(&format!("x = {string}; y = 1;"));
        assert_eq!(errors[0], "expected '}'", "{string}");
        assert!(errors[1..].iter().all(|x| x == brace), "{string}: {errors:?}");

        let node = find(script.syntax(), NodeKind::STR_EXPR).expect("no string");
        assert_eq!(&text[node.offset as usize..node.end() as usize], string);
        let error = find(node, NodeKind::ERROR).expect("no error node");
        assert_eq!(error.leaves().map(|x| x.text(&text)).collect::<String>(), skipped);
        // The statement after it is one.
        let block = find(script.syntax(), NodeKind::BLOCK_STMT).expect("no block");
        assert_eq!(block.children.iter().filter_map(|x| x.node()).count(), 2, "{string}");
    }
}

#[test]
fn an_interpolation_before_a_semicolon_has_no_brace() {
    use NodeKind::{EXPR_STMT, IF_STMT};

    // The `}` is the one of the block then, and what is before it is a
    // statement.
    let stmts = "if (c) { x = \"${a b; }\ny = 1;";
    assert_eq!(stmt_errors(stmts), ["expected '}'", "expected '\"'", "expected ';'"]);

    let text = in_fn(stmts);
    let (script, _) = parse_str(&text);
    let block = find(script.syntax(), NodeKind::BLOCK_STMT).expect("no block");
    let kinds =
        |x: &Node| x.children.iter().filter_map(|x| x.node()).map(|x| x.kind).collect::<Vec<_>>();
    assert_eq!(kinds(block), [IF_STMT, EXPR_STMT]);
    let inner = find(find(block, IF_STMT).expect("no if"), NodeKind::BLOCK_STMT).expect("no block");
    assert_eq!(kinds(inner), [EXPR_STMT, EXPR_STMT]);
    let end = block.last_token().map(|x| (x.kind, x.end() as usize));
    assert_eq!(end, Some((TokenKind::RBRACK, text.len())));
}

#[test]
fn an_interpolation_is_open_for_its_brace() {
    // Where no block is: the `}` isn't skipped for the expression that is
    // missing before it.
    let initializer = "a variable of the script can't have an initializer";
    for string in ["\"${a + }\"", "\"${ }\"", "\"b${a. } c\""] {
        let text = format!("name a; string s = {string}; fn () {{}}");
        let (script, diagnostics) = parse_str(&text);
        assert_eq!(diagnostics.len(), 2, "{string}: {diagnostics:?}");
        assert!(diagnostics[0].msg.ends_with(initializer), "{string}: {diagnostics:?}");

        let node = find(script.syntax(), NodeKind::STR_EXPR).expect("no string");
        assert_eq!(&text[node.offset as usize..node.end() as usize], string);
        let shard = find(node, NodeKind::STR_SHARD_EXPR).expect("no interpolation");
        assert_eq!(shard.last_token().map(|x| x.kind), Some(TokenKind::RBRACK), "{string}");
        assert!(find(script.syntax(), NodeKind::FN_DECL_ITEM).is_some(), "{string}");
    }
}

#[test]
fn an_empty_node_ends_where_it_starts() {
    let text = "name a; fn () { x = 1 +";
    let (script, _) = parse_str(text);
    let operand = find(script.syntax(), NodeKind::ERROR).expect("no error node");
    assert!(operand.children.is_empty());
    assert_eq!((operand.offset, operand.end()), (text.len() as u32, text.len() as u32));
}

fn group(node: &Node, text: &str, buf: &mut String) {
    let is_operator =
        matches!(node.kind, NodeKind::BIN_EXPR | NodeKind::TERNARY_EXPR | NodeKind::UNARY_EXPR);
    if is_operator {
        buf.push('(');
    }
    for child in &node.children {
        match child {
            NodeOrToken::Node(x) => group(x, text, buf),
            NodeOrToken::Token(x) if x.kind == TokenKind::WHITESPACE => (),
            NodeOrToken::Token(x) if matches!(x.kind, TokenKind::IN_KW | TokenKind::NOT_KW) => {
                buf.push_str(&format!(" {} ", x.text(text)));
            }
            NodeOrToken::Token(x) => buf.push_str(x.text(text)),
        }
    }
    if is_operator {
        buf.push(')');
    }
}

fn parse_expr(expr: &str) -> (String, usize) {
    let text = in_fn(&format!("{expr};"));
    let (script, diagnostics) = parse_str(&text);

    let mut buf = String::new();
    if let Some(stmt) = find(script.syntax(), NodeKind::EXPR_STMT) {
        group(stmt, &text, &mut buf);
    }
    (buf.trim_end_matches(';').replace("  ", " "), diagnostics.len())
}

/// The expression with each operator and its operands in parentheses.
fn grouped(expr: &str) -> String {
    let (grouped, errors) = parse_expr(expr);
    assert_eq!(errors, 0, "{expr}");
    grouped
}

fn errors(expr: &str) -> usize {
    parse_expr(expr).1
}

#[test]
fn ternaries_group_like_nvse() {
    assert_eq!(grouped("a ? b : c ? d : e"), "((a?b:c)?d:e)");
    assert_eq!(grouped("a || b ? c || d : e || f"), "((a||b)?(c||d):(e||f))");
    assert_eq!(grouped("x = a ? b : c"), "(x=(a?b:c))");
    assert_eq!(grouped("a ? (b ? c : d) : e"), "(a?((b?c:d)):e)");
    assert!(errors("a ? b ? c : d : e") > 0);
}

#[test]
fn assignments_group_to_the_right() {
    assert_eq!(grouped("a = b = c"), "(a=(b=c))");
    assert_eq!(grouped("a += b = c ? d : e"), "(a+=(b=(c?d:e)))");
    assert_eq!(grouped("a - b - c"), "((a-b)-c)");
}

#[test]
fn pairs_bind_tighter_than_other_operators() {
    assert_eq!(grouped("a :: b + c"), "((a::b)+c)");
    assert_eq!(grouped("a * b :: c"), "(a*(b::c))");
    assert_eq!(grouped("a || b :: c"), "(a||(b::c))");
    assert_eq!(grouped("-a :: b"), "((-a)::b)");
    assert_eq!(grouped("a :: b :: c"), "((a::b)::c)");
    assert_eq!(
        grouped("x = {\"k\" :: -1, \"l\" :: a.b(c)[0]}"),
        "(x={\"k\"::(-1),\"l\"::a.b(c)[0]})"
    );
}

#[test]
fn in_binds_between_bitwise_or_and_comparison() {
    assert_eq!(grouped("a == b in c"), "(a==(b in c))");
    assert_eq!(grouped("a | b in c"), "((a|b) in c)");
    assert_eq!(grouped("!a not in b"), "((!a) not in b)");
    // A list ends the operand, and anything else runs on.
    assert_eq!(grouped("a in [1, 2] == b"), "((a in [1,2])==b)");
    assert_eq!(grouped("a in b == c ? d : e"), "(a in ((b==c)?d:e))");
}

#[test]
fn in_only_takes_looser_operators_after_it() {
    assert_eq!(grouped("a in [1] == b || c"), "(((a in [1])==b)||c)");
    assert_eq!(grouped("a in [1] ? b : c"), "((a in [1])?b:c)");
    assert!(errors("a in [1] + 2") > 0);
    assert!(errors("a in [1] in [2]") > 0);
    assert!(errors("a == b in [1] + 2") > 0);
    assert!(errors("a ? b : c in [1] | d") > 0);
}

#[test]
fn ternaries_can_leave_out_their_true_branch() {
    assert_eq!(grouped("a ?: b"), "(a?:b)");
    assert_eq!(grouped("a ?: b ?: c"), "((a?:b)?:c)");
    assert_eq!(grouped("x = a || b ?: c || d"), "(x=((a||b)?:(c||d)))");
}

#[test]
fn a_slice_binds_looser_than_a_ternary() {
    assert_eq!(grouped("a : b ? c : d"), "(a:(b?c:d))");
    assert_eq!(grouped("a ? b : c : d"), "((a?b:c):d)");
    assert_eq!(grouped("a : b : c"), "((a:b):c)");
    assert_eq!(grouped("a || b : c || d"), "((a||b):(c||d))");
    assert_eq!(grouped("x = a : b"), "(x=(a:b))");
    assert_eq!(grouped("x[a + 1 : b]"), "x[((a+1):b)]");
}

#[test]
fn logical_operators_bind_looser_than_comparisons() {
    assert_eq!(grouped("a || b && c"), "(a||(b&&c))");
    assert_eq!(grouped("a && b || c"), "((a&&b)||c)");
    assert_eq!(grouped("a || b || c"), "((a||b)||c)");
    assert_eq!(grouped("a && b && c"), "((a&&b)&&c)");
    assert_eq!(grouped("a && b == c"), "(a&&(b==c))");
    assert_eq!(grouped("a != b && c"), "((a!=b)&&c)");
    assert_eq!(grouped("a || b != c"), "(a||(b!=c))");
}

#[test]
fn equality_binds_looser_than_order() {
    assert_eq!(grouped("a == b < c"), "(a==(b<c))");
    assert_eq!(grouped("a < b == c"), "((a<b)==c)");
    assert_eq!(grouped("a != b <= c"), "(a!=(b<=c))");
    assert_eq!(grouped("a > b != c"), "((a>b)!=c)");
    assert_eq!(grouped("a == b >= c"), "(a==(b>=c))");
    assert_eq!(grouped("a == b != c"), "((a==b)!=c)");
    assert_eq!(grouped("a < b <= c > d >= e"), "((((a<b)<=c)>d)>=e)");
}

#[test]
fn bitwise_operators_bind_between_comparisons_and_shifts() {
    assert_eq!(grouped("a < b | c"), "(a<(b|c))");
    assert_eq!(grouped("a | b < c"), "((a|b)<c)");
    assert_eq!(grouped("a == b & c"), "(a==(b&c))");
    // `&` is the tighter one of the two.
    assert_eq!(grouped("a | b & c"), "(a|(b&c))");
    assert_eq!(grouped("a & b | c"), "((a&b)|c)");
    assert_eq!(grouped("a | b | c"), "((a|b)|c)");
    assert_eq!(grouped("a & b & c"), "((a&b)&c)");
    assert_eq!(grouped("a & b << c"), "(a&(b<<c))");
    assert_eq!(grouped("a >> b & c"), "((a>>b)&c)");
    assert_eq!(grouped("a | b >> c"), "(a|(b>>c))");
    assert_eq!(grouped("a << b | c"), "((a<<b)|c)");
}

#[test]
fn shifts_bind_looser_than_sums_and_sums_than_products() {
    assert_eq!(grouped("a << b + c"), "(a<<(b+c))");
    assert_eq!(grouped("a + b << c"), "((a+b)<<c)");
    assert_eq!(grouped("a >> b - c"), "(a>>(b-c))");
    assert_eq!(grouped("a - b >> c"), "((a-b)>>c)");
    assert_eq!(grouped("a << b >> c"), "((a<<b)>>c)");

    assert_eq!(grouped("a + b * c"), "(a+(b*c))");
    assert_eq!(grouped("a * b + c"), "((a*b)+c)");
    assert_eq!(grouped("a - b / c"), "(a-(b/c))");
    assert_eq!(grouped("a % b - c"), "((a%b)-c)");
    assert_eq!(grouped("a + b ^ c"), "(a+(b^c))");
    assert_eq!(grouped("a ^ b + c"), "((a^b)+c)");
    assert_eq!(grouped("a + b - c + d"), "(((a+b)-c)+d)");
    // A power is a product like the other ones, and groups to the left.
    assert_eq!(grouped("a * b / c % d ^ e"), "((((a*b)/c)%d)^e)");
    assert_eq!(grouped("a ^ b ^ c"), "((a^b)^c)");
    assert_eq!(grouped("a ^ b * c"), "((a^b)*c)");
}

#[test]
fn every_level_is_between_the_ones_next_to_it() {
    assert_eq!(
        grouped("x = a : b ? c : d || e && f == g < h | i & j << k + l * m :: -n"),
        "(x=(a:(b?c:(d||(e&&(f==(g<(h|(i&(j<<(k+(l*(m::(-n))))))))))))))"
    );
    assert_eq!(
        grouped("-a :: b * c + d << e & f | g < h == i && j || k ? l : m"),
        "((((((((((((-a)::b)*c)+d)<<e)&f)|g)<h)==i)&&j)||k)?l:m)"
    );
}

#[test]
fn operators_before_an_operand_bind_tighter_than_the_ones_between_two() {
    assert_eq!(grouped("-a * b"), "((-a)*b)");
    assert_eq!(grouped("a * -b"), "(a*(-b))");
    assert_eq!(grouped("!a && !b"), "((!a)&&(!b))");
    assert_eq!(grouped("~a | ~b"), "((~a)|(~b))");
    assert_eq!(grouped("$a + #b"), "(($a)+(#b))");
    assert_eq!(grouped("a - -b"), "(a-(-b))");
    assert_eq!(grouped("a & &b"), "(a&(&b))");
    assert_eq!(grouped("a * *b"), "(a*(*b))");
    assert_eq!(grouped("- - a"), "(-(-a))");
    assert_eq!(grouped("!-~a"), "(!(-(~a)))");
    // And looser than what goes after one.
    assert_eq!(grouped("-a[0]"), "(-a[0])");
    assert_eq!(grouped("-a.b(c)"), "(-a.b(c))");
    assert_eq!(grouped("-a++"), "(-a++)");
    assert_eq!(grouped("$a[0] + b"), "(($a[0])+b)");
}

#[test]
fn every_assignment_groups_to_the_right() {
    for op in ["=", "+=", "-=", "*=", "/=", "%=", "^=", "|=", "&="] {
        assert_eq!(grouped(&format!("a {op} b {op} c")), format!("(a{op}(b{op}c))"), "{op}");
        assert_eq!(grouped(&format!("a {op} b : c")), format!("(a{op}(b:c))"), "{op}");
        assert_eq!(grouped(&format!("a {op} b || c")), format!("(a{op}(b||c))"), "{op}");
    }
}
