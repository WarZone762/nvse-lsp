//! What converts to what, and how far the source of a value can be trusted.

use super::*;

#[test]
fn inference_never_causes_an_error() {
    assert_eq!(errors("foo = 1; string s = foo; int i = foo; ref rf = foo;"), []);
}

#[test]
fn number_into_a_ref_variable_is_valid() {
    assert_eq!(errors("ref a = 0; ref b = 5; int i; ref c = i; c = 1; ref d = true;"), []);
}

#[test]
fn refs_do_not_coerce_to_number() {
    assert_eq!(errors("ref rf; int i = rf;")[0].0, "Cannot convert from ref to number");
}

#[test]
fn numbers_do_not_fit_form_params() {
    assert_eq!(errors("ref x; IsReference(x); IsFormValid(x);"), []);
    assert_eq!(errors("IsReference(0);").len(), 1);
}

#[test]
fn bools_and_numbers_convert() {
    assert_eq!(errors("int a = true; ref rf; int b = IsReference(rf); Assert(1);"), []);
}

#[test]
fn overlapping_sets_are_not_errors() {
    assert_eq!(errors("ref rf = GetSelf(); rf.IsInCombat(); ref x = GetActorValue(1);"), []);
    assert_eq!(errors("int n = GetActorValue(1); string s = $GetActorValue(1);"), []);
}

#[test]
fn disjoint_forms_are_errors() {
    let errors = errors("ref rf; if (IsBaseForm(rf)) { rf.GetDead(); }");
    assert_eq!(errors[0].1, DeclSource::Bundled);
}

#[test]
fn diagnostics_carry_their_declaration_source() {
    assert_eq!(errors("string s = 1;")[0].1, DeclSource::User);
    assert_eq!(errors("Print(1);")[0].1, DeclSource::Bundled);
    assert_eq!(errors("ar_Append(1, 2);")[0].1, DeclSource::Override);
    assert_eq!(errors("ref rf = GetSelf(); int x = rf;")[0].1, DeclSource::Bundled);
}

#[test]
fn sources_follow_values_through_expressions() {
    assert_eq!(errors("int x = c ? GetSelf() : GetSelf();")[0].1, DeclSource::Bundled);
    assert_eq!(errors("int x = c ? \"\" : GetSelf();")[0].1, DeclSource::Bundled);
    assert_eq!(errors("int x = c ? \"\" : \"\";")[0].1, DeclSource::User);
    assert_eq!(errors("int x = GetTimeStamp()[0:1];")[0].1, DeclSource::Bundled);
}

#[test]
fn operators_follow_nvse_rules() {
    assert_eq!(errors("string s = \"a\" + \"b\"; int i = 1 + 2; string t = \"a\" * 2;"), []);
    assert_eq!(errors("ref rf; if (rf == 0) {} if (rf == rf) {} string s; if (s < s) {}"), []);
    assert_eq!(errors("1 + \"a\";").len(), 1);
    assert_eq!(errors("ref rf; rf - 1;").len(), 1);
    assert_eq!(errors("ref rf; if (rf < 1) {}").len(), 1);
    assert_eq!(errors("if (1 == \"a\") {}").len(), 1);
}

#[test]
fn plugin_forms_prove_nothing() {
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", true);
    db.add_form(source, "MyCell".into(), Ty::form(FormType::CELL));
    let file_id = add_doc(&mut db, "test", &in_fn("int a = mycell + 1; mycell.GetDead();"));
    for _ in db.analyze_workspace() {}
    assert_eq!(db[file_id].type_diagnostics, []);
    assert!(db[file_id].unknowns.is_empty());
}

#[test]
fn the_player_is_proven() {
    let mut db = Database::new();
    db.load_json();
    assert_eq!(probes_db(&mut db, &in_fn("probe(PlayerREF);"))[0].0, Ty::form(FormType::ACHR));
}

#[test]
fn precedence_matches_nvse() {
    assert_eq!(errors("int n; string s = n > 0 ? \"a\" : \"b\";"), []);
    assert_eq!(errors("array a; if (*a == 0) {} int n = -1 + 2; string s = $n + \"\";"), []);
}
