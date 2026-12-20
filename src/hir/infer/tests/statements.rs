//! What each kind of statement declares, and that every part of it is checked.

use super::*;

#[test]
fn every_name_of_a_declaration_has_its_type() {
    let probes = probes(&in_fn(
        "string a, b; probe(a); probe(b); int c = 5; probe(c); int d, e = 5; probe(d); probe(e);",
    ));
    assert_eq!(probes[0].0, Ty::string().or_nothing());
    assert_eq!(probes[1].0, Ty::string().or_nothing());
    assert_eq!(probes[3].0, Ty::number());
    assert_eq!(probes[4].0, probes[2].0);
    assert_eq!(errors("string a, b; b = 1;").len(), 1);
}

#[test]
fn wildcard_arms_are_checked() {
    assert_eq!(probes(&in_fn("match (x) { 1 -> { probe(1); } _ -> { probe(2); } }")).len(), 2);
    assert_eq!(errors("match (x) { _ -> { string s = 1; } }").len(), 1);
}

#[test]
fn wildcards_keep_the_place_of_keys_and_values() {
    let constraints = constraints(&in_fn("array m = {\"k\"::1}; for ([string k, _] in m) {}"));
    let is_local = |tv: &TyVar| matches!(tv.root, TvRoot::Local(..)) && tv.path.is_empty();
    // A string is the key of the map, where its value is a number.
    assert!(
        constraints
            .iter()
            .any(|x| matches!(x, Constraint::Lower(ty, tv) if *ty == Ty::string() && is_local(tv)))
    );
}

#[test]
fn a_name_in_another_scope_is_another_variable() {
    assert_eq!(
        errors("for (int i = 0; i < 3; i += 1) {} for (string i in t) { string s = i; }"),
        []
    );
    assert_eq!(errors("fn foo(int x) { int y = x + 1; }; fn bar(string x) { string s = x; };"), []);
    assert_eq!(errors("ref f = fn (int x) -> x + 1; ref g = fn (string x) -> x;"), []);
    assert_eq!(errors("int x = 1; if (c) { x = 2; string x = \"\"; }"), []);
    assert_eq!(errors("{ string x; } { int x; x = \"\"; }").len(), 1);
}

#[test]
fn every_part_of_a_for_header_is_checked() {
    let probes =
        probes(&in_fn("int i; for (i = probe(1); probe(2); probe(3)) {} for (;; probe(4)) {}"));
    assert_eq!(probes.len(), 4);
}

#[test]
fn a_break_and_a_continue_are_in_a_loop() {
    let stmts = "while (x) { break; } for (int i = 0; i < 3; i++) { continue; } for (ref v in \
                 list) { break; } for ([int k, _] in list) { continue; }";
    assert_eq!(said(stmts), [""; 0]);
    // However deep, and whatever else is around them.
    let stmts = "while (x) { if (y) { continue; } else { { break; } } match (y) { 1 -> { break; } \
                 _ -> { continue; } } }";
    assert_eq!(said(stmts), [""; 0]);
    let stmts = "while (x) { for (int i = 0; i < 3; i++) { if (i) { break; } } continue; }";
    assert_eq!(said(stmts), [""; 0]);
    assert_eq!(said_of("GameMode { while (x) { break; } }"), [""; 0]);

    let no_break = "a 'break' needs a loop around it";
    let no_continue = "a 'continue' needs a loop around it";
    assert_eq!(said("break; continue;"), [no_break, no_continue]);
    assert_eq!(said("if (x) { break; } else { continue; }"), [no_break, no_continue]);
    assert_eq!(said("match (x) { 1 -> { break; } }"), [no_break]);
    assert_eq!(said("while (x) {} break;"), [no_break]);
    assert_eq!(said_of("GameMode { break; } MenuMode::1 { continue; }"), [no_break, no_continue]);
    assert_eq!(covered("if (x) { break; }"), ["break"]);
    assert_eq!(covered("CONTINUE ;"), ["CONTINUE"]);

    // It is an error of the script alone.
    let said = published(&mut Database::new(), &in_fn("break;"));
    assert_eq!(said, [(Severity::Error, no_break.to_string())]);
}

#[test]
fn a_function_in_a_loop_is_in_none() {
    let no_break = "a 'break' needs a loop around it in its own function";
    let no_continue = "a 'continue' needs a loop around it in its own function";
    assert_eq!(said("while (x) { f = fn () { break; }; }"), [no_break]);
    assert_eq!(said("while (x) { fn f() { continue; }; }"), [no_continue]);
    assert_eq!(said("for (ref v in list) { f = fn () { if (v) { break; } }; }"), [no_break]);
    assert_eq!(said("while (g(fn () { break; })) {}"), [no_break]);
    // What it has after the function is in the loop.
    assert_eq!(said("while (x) { f = fn () { return; }; break; }"), [""; 0]);
    // And a loop in a function is one.
    assert_eq!(said("f = fn () { while (x) { break; } };"), [""; 0]);
    assert_eq!(said("fn f() { while (x) { continue; } };"), [""; 0]);
    assert_eq!(said("while (x) { f = fn () { while (y) { break; } }; }"), [""; 0]);
    // A function with one line has no statement.
    assert_eq!(said("while (x) { f = fn () -> 1; break; }"), [""; 0]);
}

#[test]
fn a_loop_that_does_not_parse_is_not_missing() {
    // The loop is still being typed, and its error is the one to fix.
    assert_eq!(said("while (x)\n break;"), [""; 0]);
    assert_eq!(said("for (int i = 0; i < 3; i++)\n continue;"), [""; 0]);
    assert_eq!(said("while (x) { f = fn () { x = ; break; }; }"), [""; 0]);
    assert_eq!(said("x = ; break;"), [""; 0]);
    // Wherever in the function the error is.
    assert_eq!(said("while (x)\n if (y) { break; }"), [""; 0]);
    assert_eq!(said("if (y) { continue; } x = ;"), [""; 0]);
    // An error of another function is none of this one.
    let no_break = "a 'break' needs a loop around it";
    assert_eq!(said("f = fn () { x = ; }; g = fn () { break; };"), [no_break]);
    assert_eq!(said_of("GameMode { x = ; } MenuMode::1 { break; }"), [no_break]);
    // And a warning is none at all.
    assert_eq!(said("x = 0B101; break;"), [no_break]);
}

#[test]
fn a_block_has_one_match() {
    let second = "xNVSE compiles only one 'match' in a block: this one needs braces around it";
    let arms = "{ 1 -> {} }";
    let two = format!("match (x) {arms} match (y) {arms}");
    assert_eq!(said(&two), [second]);
    assert_eq!(covered(&format!("match (x) {arms} y = 1; MATCH (y) {arms}")), ["MATCH"]);
    assert_eq!(said(&format!("{two} match (z) {arms}")), [second; 2]);
    // Whatever block it is, and whatever arms they have.
    assert_eq!(said(&format!("while (x) {{ {two} }}")), [second]);
    assert_eq!(said(&format!("match (x) {{ n: n > 0 -> {{ {two} }} }}")), [second]);
    assert_eq!(said(&format!("f = fn () {{ {two} }};")), [second]);
    assert_eq!(said_of(&format!("GameMode {{ {two} }}")), [second]);
    assert_eq!(said(&format!("match (x) {arms} match (y) {{ n: n > 1 -> {{}} }}")), [second]);

    // A block in the block is another one.
    let one = format!("match (x) {arms}");
    for stmts in [
        format!("{one} {{ {one} }}"),
        format!("{one} if (x) {{ {one} }}"),
        format!("if (x) {{ {one} }} {one}"),
        format!("if (x) {{ {one} }} else {{ {one} }}"),
        format!("if (x) {{ {one} }} if (y) {{ {one} }}"),
        format!("while (x) {{ {one} }} {one}"),
        format!("match (x) {{ 1 -> {{ {one} }} 2 -> {{ {one} }} }}"),
        format!("match (x) {{ n: n > 0 -> {{ {one} }} }}"),
        format!("{one} f = fn () {{ {one} }};"),
    ] {
        assert_eq!(said(&stmts), [""; 0], "{stmts}");
    }
    assert_eq!(said_of(&format!("GameMode {{ {one} }} MenuMode::1 {{ {one} }}")), [""; 0]);

    // One that doesn't parse is not one to count.
    assert_eq!(said(&format!("match (x)\n match (y) {arms}")), [""; 0]);
    assert_eq!(said(&format!("match (x) {{ 1 -> }} match (y) {arms}")), [""; 0]);

    let said = published(&mut Database::new(), &in_fn(&two));
    assert_eq!(said, [(Severity::Error, second.to_string())]);
}
