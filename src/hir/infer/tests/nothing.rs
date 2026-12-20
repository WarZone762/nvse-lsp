//! What holds nothing: a variable before a form, an array or a string is
//! stored in it, and one that is stored the ID of no form.

use super::*;

/// What NVSE has in place of a command that is called on no form.
fn no_form(name: &str) -> (String, DeclSource) {
    let msg = format!(
        "'{name}' holds nothing here: NVSE has an error in place of a command that is called on it"
    );
    (msg, DeclSource::User)
}

/// What NVSE has in place of an element of no array and no string.
fn no_elements(name: &str) -> (String, DeclSource) {
    let msg =
        format!("'{name}' holds nothing here: NVSE has an error in place of an element of it");
    (msg, DeclSource::User)
}

#[test]
fn a_variable_holds_nothing_that_is_stored_no_form() {
    let probes = fn_probes(&in_fn(
        "ref x = null; probe(x); x = GetSelf(); probe(x); x = 0; probe(x); ref y = x; probe(y); x \
         = 5; probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::none());
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
    assert_eq!(probes[2].0, Ty::none());
    assert_eq!(probes[3].0, Ty::none());
    // Any other number is the ID of a form that is not known here, or of
    // none.
    assert_eq!(probes[4].0, Ty::ref_().or_nothing());
}

#[test]
fn a_string_variable_holds_a_string_once_it_is_stored_anything() {
    let probes = fn_probes(&in_fn(
        "string s; probe(s); s = GetName(); probe(s); string t = s; probe(t); int i; probe(i);",
    ));
    assert_eq!(probes[0].0, Ty::string().or_nothing());
    assert_eq!(probes[1].0, Ty::string());
    assert_eq!(probes[2].0, Ty::string());
    // A number is never nothing: it is 0.
    assert_eq!(probes[3].0, Ty::number());

    // One that is declared with a value holds a string wherever it is read,
    // even where the value is a variable that holds none.
    let probes = fn_probes(&in_fn(
        "string e; string t = e; probe(t); ref f = fn () { t = GetName(); }; f(); probe(t); array \
         u; u = GetRefs(200); ref g = fn () { u = GetRefs(200); }; g(); probe(u);",
    ));
    assert_eq!(probes[0].0, Ty::string());
    assert_eq!(probes[1].0, Ty::string());
    // An array can be stored one that is none.
    assert!(probes[2].0.overlaps(&Ty::none()));
}

#[test]
fn a_command_returns_what_might_be_no_form_and_no_array() {
    let probes = fn_probes(&in_fn(
        "probe(GetSelf()); probe(GetRefs(200)); probe(GetName()); \
         probe(GetActorValue(\"Health\"));",
    ));
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
    assert!(probes[1].0.overlaps(&Ty::none()) && probes[1].0.as_array().is_some());
    // A string is one where a command is declared to return it, and what
    // is a number as well is 0.
    assert_eq!(probes[2].0, Ty::string());
    assert_eq!(probes[3].0, Ty::number().union(&Ty::ref_()));
}

#[test]
fn a_test_of_a_variable_says_whether_it_holds_something() {
    let narrowed = |cond: &str| {
        let probes = fn_probes(&in_fn(&format!(
            "ref x = GetSelf(); if ({cond}) {{ probe(x); }} else {{ probe(x); }} probe(x);"
        )));
        assert_eq!(probes[2].0, Ty::ref_().or_nothing(), "{cond}");
        (probes[0].0.clone(), probes[1].0.clone())
    };
    let (something, nothing) = (Ty::ref_(), Ty::none());
    for cond in ["x", "(x)", "!!x", "x != null", "x != 0", "x != (NULL)", "!(x == 0)"] {
        assert_eq!(narrowed(cond), (something.clone(), nothing.clone()), "{cond}");
    }
    for cond in ["!x", "!(x)", "x == null", "x == 0", "(x == 0)", "!(x != null)"] {
        assert_eq!(narrowed(cond), (nothing.clone(), something.clone()), "{cond}");
    }
    // Any other number is the ID of some form, which says nothing.
    let unknown = Ty::ref_().or_nothing();
    assert_eq!(narrowed("x == 5"), (unknown.clone(), unknown.clone()));

    // The same goes for an array, and for a string variable, which holds a
    // string once it is stored one.
    let probes = fn_probes(&in_fn(
        "array t = GetRefs(200); if (t) { probe(t); } else { probe(t); } string s; if (!s) { \
         probe(s); } else { probe(s); }",
    ));
    assert!(!probes[0].0.overlaps(&Ty::none()) && probes[0].0.as_array().is_some());
    assert_eq!(probes[1].0, Ty::none());
    assert_eq!(probes[2].0, Ty::none());
    assert_eq!(probes[3].0, Ty::string());
}

#[test]
fn a_test_of_a_form_is_true_of_no_variable_that_holds_nothing() {
    let probes = fn_probes(&in_fn(
        "ref x = GetSelf(); if (x.IsActor()) { probe(x); } else { probe(x); } if (!x) { if \
         (x.IsActor()) { probe(x); } }",
    ));
    assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::forms(form_sets::ACTOR)).or_nothing());
    // Where the flow says that it holds nothing, the branch goes by the test.
    assert_eq!(probes[2].0, Ty::forms(form_sets::ACTOR));
}

#[test]
fn a_test_that_is_at_odds_with_the_flow_is_what_its_branch_goes_by() {
    // The script has the test for a reason, which is not known here.
    let probes = fn_probes(&in_fn(
        "ref x = null; if (x) { probe(x); } else { probe(x); } if (x != null) { probe(x); } \
         probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_());
    assert_eq!(probes[1].0, Ty::none());
    assert_eq!(probes[2].0, Ty::ref_());
    assert_eq!(probes[3].0, Ty::ref_().or_nothing());

    assert_eq!(errors("ref rf = null; if (rf) { rf.Disable(); }"), []);
    assert_eq!(errors("ref rf = null; if (rf == null) { return; } rf.Disable();"), []);
    // The test itself is of a variable that holds nothing, and is all that
    // is said.
    assert_eq!(errors("ref rf = null; if (rf.IsActor()) { rf.Kill(); }"), [no_form("rf")]);
}

#[test]
fn a_command_is_called_on_no_variable_that_holds_nothing() {
    assert_eq!(errors("ref rf = null; rf.Disable();"), [no_form("rf")]);
    assert_eq!(errors("ref rf = 0; (rf).Disable();"), [no_form("rf")]);
    assert_eq!(errors("ref rf = GetSelf(); rf = null; PrintC(rf.GetName());"), [no_form("rf")]);
    assert_eq!(errors("ref rf = null; ref q = rf; q.Disable();"), [no_form("q")]);
    // A condition that is true of nothing else proves it like the script's
    // own `null` does, whatever the variable held before.
    for stmts in [
        "if (!rf) { rf.Disable(); }",
        "if (rf == null) { rf.Disable(); }",
        "if (rf) {} else { rf.Disable(); }",
        "if (rf != 0) { return; } rf.Disable();",
        "while (!rf) { rf.Disable(); rf = GetSelf(); }",
    ] {
        assert_eq!(errors(&format!("ref rf = GetSelf(); {stmts}")), [no_form("rf")], "{stmts}");
    }
}

#[test]
fn an_element_is_taken_of_no_variable_that_holds_nothing() {
    let array = "array t = GetRefs(200); int i;";
    assert_eq!(errors(&format!("{array} if (!t) {{ i = t[0]; }}")), [no_elements("t")]);
    assert_eq!(errors(&format!("{array} if (!t) {{ i = *t; }}")), [no_elements("t")]);
    assert_eq!(errors(&format!("{array} if (!t) {{ i = t[0:1][0]; }}")), [no_elements("t")]);
    assert_eq!(errors("string s; string c; if (!s) { c = s[0]; }"), [no_elements("s")]);
    // What is no variable has no name to say.
    assert_eq!(errors(&format!("{array} if (!t) {{ i = (i ? t : t)[0]; }}")), [(
        "This is nothing here: NVSE has an error in place of an element of it".into(),
        DeclSource::User
    )]);
}

#[test]
fn what_might_hold_something_is_not_said_to_hold_nothing() {
    for stmts in [
        // A variable that is declared without a value might be stored one
        // by what the server doesn't see.
        "ref rf; rf.Disable();",
        "array t; int i = t[0];",
        "string s; string c = s[0];",
        "ref rf = GetSelf(); rf.Disable();",
        "ref rf = 5; rf.Disable();",
        "ref rf = null; if (c) { rf = GetSelf(); } rf.Disable();",
        "ref rf = null; while (c) { rf.Disable(); rf = GetSelf(); }",
        "ref rf = null; ref f = fn () { rf = GetSelf(); }; f(); rf.Disable();",
        "ref rf = GetSelf(); if (rf.IsActor()) {} else { rf.Disable(); }",
        "ref rf = GetSelf(); if (rf) { rf.Disable(); }",
        "ref rf = GetSelf(); if (rf == null) { return; } rf.Disable();",
    ] {
        assert_eq!(errors(stmts), [], "{stmts}");
    }
}

#[test]
fn a_call_might_store_in_a_variable_of_the_script() {
    // Another script can store in one, and a call might run it.
    let block =
        |stmts: &str| diagnostics(&format!("name q; ref target; GameMode {{ int i; {stmts} }}"));
    assert_eq!(block("target = null; FindTarget(); target.Disable();"), []);
    assert_eq!(block("if (!target) { FindTarget(); target.Disable(); }"), []);
    assert_eq!(block("if (!target) { i = GetSecondsPassed(); target.Disable(); }"), []);
    // Nothing else runs where there is no call.
    assert_eq!(block("target = null; target.Disable();"), [no_form("target")]);
    assert_eq!(block("if (!target) { i = 1; target.Disable(); }"), [no_form("target")]);
    // And a variable of a function is one that only the function stores in.
    assert_eq!(block("ref rf = null; FindTarget(); rf.Disable();"), [no_form("rf")]);
    assert_eq!(block("ref rf = target; if (!rf) { FindTarget(); rf.Disable(); }"), [no_form("rf")]);
}

#[test]
fn nothing_goes_where_a_variable_of_its_kind_goes() {
    // What a command does with no form is not known here.
    let stmts = "ref rf = null; ref box = GetSelf(); box.AddItem(rf, 1); ref q = rf; if (rf == \
                 box) {} array t = [rf]; PrintC(\"${rf}\"); string s; if (!s) { s = s + \"a\"; \
                 PrintC(s); int n = sv_Length(s); }";
    assert_eq!(errors(stmts), []);
    assert_eq!(errors("array t = GetRefs(200); if (!t) { int n = ar_Size(t); array u = t; }"), []);
}

#[test]
fn a_variable_that_holds_nothing_is_still_of_its_kind() {
    // NVSE compiles it by what it is declared as.
    let said = |stmts: &str| errors(stmts).into_iter().map(|x| x.0).collect_vec();
    assert_eq!(said("ref rf = null; int i = rf;"), ["Cannot convert from ref to number"]);
    assert_eq!(said("ref rf = null; string s = rf;"), ["Cannot convert from ref to string"]);
    assert_eq!(said("ref rf = null; if (rf > 1) {}"), ["Invalid operand types ref and 1"]);
    assert_eq!(said("ref rf = null; PrintC(rf);"), ["Cannot convert from ref to string"]);
    // And what is of another kind than is needed is said to be that alone.
    assert_eq!(said("string s; if (!s) { s.Disable(); }"), [
        "Cannot convert from string to Reference"
    ]);
    assert_eq!(
        said("ref rf = null; int i = rf[0];"),
        ["Cannot convert from ref to string | array"]
    );
}
