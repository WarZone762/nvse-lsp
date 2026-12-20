//! What each kind of statement declares, and that every part of it is checked.

use super::*;

#[test]
fn every_name_of_a_declaration_has_its_type() {
    let probes = probes(&in_fn(
        "string a, b; probe(a); probe(b); int c = 5; probe(c); int d, e = 5; probe(d); probe(e);",
    ));
    assert_eq!(probes[0].0, Ty::string());
    assert_eq!(probes[1].0, Ty::string());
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
