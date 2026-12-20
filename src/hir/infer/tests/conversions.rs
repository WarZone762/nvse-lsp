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
fn null_is_the_number_0() {
    // A `ref` variable takes it as it takes any number, and a form is
    // compared with it as with any number: on its left.
    let stmts = "ref rf = null; rf = (null); int i = null + 1; if (rf == null || rf != null) {} \
                 ref box = GetSelf(); box.AddItem(rf, null); while (null) {} array t = [null, 1];";
    assert_eq!(errors(stmts), []);

    let note = ": 'null' is the number 0";
    let said = |stmts: &str| errors(stmts).into_iter().map(|x| x.0).collect_vec();
    assert_eq!(said("string s = null;"), [format!("Cannot convert from 0 to string{note}")]);
    assert_eq!(said("array t; t = (null);"), [format!("Cannot convert from 0 to array{note}")]);
    assert_eq!(said("ref rf; rf.MoveTo(null);"), [format!(
        "Cannot convert from 0 to Reference{note}"
    )]);
    assert_eq!(said("ref g = fn (ref x) {}; g(null);"), [format!(
        "Cannot convert from 0 to ref{note}"
    )]);
    assert_eq!(said("ref rf; if (null == rf) {}"), [format!(
        "Invalid operand types 0 and ref{note}"
    )]);
    assert_eq!(said("string s; if (s == null) {}"), [format!(
        "Invalid operand types string and 0{note}"
    )]);
    // Each value of the list of an `in` is compared like that.
    let not_compared = [format!("Invalid operand types string and 0{note}")];
    assert_eq!(said("string s; if (s in [null]) {}"), not_compared);
    assert_eq!(said("string s; if (null in [1, s]) {}"), [format!(
        "Invalid operand types 0 and string{note}"
    )]);
    // What an operator makes of a `null` is none.
    assert_eq!(said("array t; t -= null;"), [
        "Cannot convert from array to number",
        "Cannot convert from number to array"
    ]);
    // A 0 that the script says is one needs no telling.
    assert_eq!(said("string s = 0;"), ["Cannot convert from 0 to string"]);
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

#[test]
fn a_diagnostic_is_where_the_value_is() {
    let text = in_fn("string s = 12345; int n = \"abc\" + \"d\";");
    let mut db = Database::new();
    db.load_functions();
    let file_id = add_doc(&mut db, "test", &text);
    for _ in db.analyze_workspace() {}

    let at = db[file_id].type_diagnostics.iter().map(|x| {
        let (start, end) = (x.offset as usize, (x.offset + x.len) as usize);
        &text[start..end]
    });
    assert_eq!(at.collect_vec(), ["12345", "\"abc\" + \"d\""]);

    // An argument of a function is the one that is wrong.
    let at = |stmts: &str| {
        let text = in_fn(&format!("ref f = fn (string s, int n) {{}}; {stmts}"));
        let mut db = Database::new();
        db.load_functions();
        let file_id = add_doc(&mut db, "test", &text);
        for _ in db.analyze_workspace() {}
        let covered = db[file_id]
            .type_diagnostics
            .iter()
            .map(|x| text[x.offset as usize..(x.offset + x.len) as usize].to_string());
        covered.collect_vec()
    };
    assert_eq!(at("f(\"a\", \"b\");"), ["\"b\""]);
    assert_eq!(at("Call(f, \"a\", \"b\");"), ["\"b\""]);
    assert_eq!(at("Call(f, 1, 2);"), ["1"]);
}

#[test]
fn a_sum_with_what_has_no_value_says_nothing_of_the_sum() {
    let said = errors("int x = 5[0] + 1; string s = \"a\" + 5[0];");
    assert!(!said.iter().any(|x| x.0.starts_with("Invalid operand types")), "{said:?}");
    // A product with it is a number, and no string to say more of.
    let subscript =
        [("Cannot convert from number to string | array".to_string(), DeclSource::User)];
    for stmts in ["int a; int n = 2 * a[0];", "int a; int n = a[0] * 2;"] {
        assert_eq!(errors(stmts), subscript, "{stmts}");
    }
    // Nor of a comparison.
    let said =
        errors("int a = 5[0] == 1; int b = \"a\" != 5[0]; int c = 5[0] < 1; int d = 1 >= 5[0];");
    assert!(!said.iter().any(|x| x.0.starts_with("Invalid operand types")), "{said:?}");
}
