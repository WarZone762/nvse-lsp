//! What a condition says of a form in the branches that it guards.

use super::*;
use crate::hir::constraint::TvProj;

#[test]
fn guards_intersect_and_subtract() {
    let probes =
        fn_probes(&in_fn("ref x; if (x.IsActor()) { probe(x); } else { probe(x); } probe(x);"));
    assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::forms(form_sets::ACTOR)).or_nothing());
    assert_eq!(probes[2].0, Ty::ref_().or_nothing());
}

#[test]
fn narrowed_values_contribute_their_flow_type_only() {
    let probes = fn_probes(&in_fn("ref x; if (x.IsActor()) { probe(x); } probe(x);"));
    assert!(!probes[0].1);
    assert!(probes[1].1);
}

#[test]
fn fields_of_a_narrowed_variable_stay_its_own() {
    let mut db = Database::new();
    db.load_functions();
    let text = in_fn("ref q; if (IsReference(q)) { q.count = 1; }");
    let file_id = add_doc(&mut db, "test", &text);
    for _ in db.analyze_workspace() {}

    let count = [TvProj::Field("count".into())];
    let fields = db[file_id].constraints.iter().filter_map(|x| match x {
        Constraint::Lower(_, tv) if tv.path == count => Some(&tv.root),
        _ => None,
    });
    assert!(matches!(fields.collect_vec().as_slice(), [TvRoot::Local(..)]));
}

#[test]
fn guards_combine() {
    let probes = fn_probes(&in_fn(
        "ref x; if (!x.IsActor()) { return; } probe(x); ref y; if (IsReference(y) && y.IsActor()) \
         { probe(y); } ref z; z.IsActor() && probe(z);",
    ));
    assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[1].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[2].0, Ty::forms(form_sets::ACTOR));
}

#[test]
fn get_type_narrows_to_the_base_and_its_references() {
    let probes = fn_probes(&in_fn(
        "ref x; if (GetType(x) == 40) { probe(x); } else { probe(x); } if (x.GetType() == 42) { \
         probe(x); }",
    ));
    let weapon = Ty::form(FormType::WEAP).union(&Ty::form(FormType::REFR));
    assert_eq!(probes[0].0, weapon);
    assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::form(FormType::WEAP)).or_nothing());
    assert_eq!(probes[2].0, Ty::form(FormType::ACHR));
}

#[test]
fn get_type_inequality_inverts() {
    let probes = fn_probes(&in_fn("ref x; if (GetObjectType(x) != 40) { return; } probe(x);"));
    assert_eq!(probes[0].0, Ty::form(FormType::WEAP).union(&Ty::form(FormType::REFR)));
}

#[test]
fn guards_prevent_errors_on_narrowed_forms() {
    assert_eq!(errors("ref rf; if (rf.IsActor()) { rf.Kill(); }"), []);
    assert_eq!(errors("ref rf; if (GetType(rf) == 42) { rf.Kill(); }"), []);
}

#[test]
fn a_guard_is_one_in_parentheses_and_on_either_side_of_a_test() {
    let reference = Ty::forms(form_sets::REFERENCE);
    let narrowed = |cond: &str| {
        fn_probes(&in_fn(&format!(
            "ref x; int c; if ({cond}) {{ probe(x); }} else {{ probe(x); }}"
        )))
    };
    assert_eq!(narrowed("IsReference(x)")[0].0, reference);
    assert_eq!(narrowed("(IsReference(x))")[0].0, reference);
    assert_eq!(narrowed("((x.IsActor()))")[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(narrowed("!(IsBaseForm(x))")[0].0, reference);
    assert_eq!(narrowed("IsBaseForm(x)")[1].0, reference);

    // Either side of an `||` is false where it is.
    let left = fn_probes(&in_fn("ref x; int c; if (!x.IsActor() || c) { return; } probe(x);"));
    assert_eq!(left[0].0, Ty::forms(form_sets::ACTOR));
    let right = fn_probes(&in_fn("ref x; int c; if (c || !IsReference(x)) { return; } probe(x);"));
    assert_eq!(right[0].0, reference);
    // And one of them might be true where it is, which says nothing.
    assert_eq!(narrowed("x.IsActor() || c")[0].0, Ty::ref_().or_nothing());
    assert_eq!(narrowed("x.IsActor() && c")[1].0, Ty::ref_().or_nothing());
}

#[test]
fn what_is_no_test_of_a_form_is_no_guard() {
    let unguarded = |cond: &str| {
        let probes = fn_probes(&in_fn(&format!(
            "ref x; int c; if ({cond}) {{ probe(x); }} else {{ probe(x); }} probe(x);"
        )));
        assert_eq!(
            probes.iter().map(|x| &x.0).collect_vec(),
            [&Ty::ref_().or_nothing(); 3],
            "{cond}"
        );
    };
    // Only `!` turns a test around.
    unguarded("-x.IsActor()");
    unguarded("~IsReference(x)");
    // Only `==` and `!=` test for a type code.
    unguarded("GetType(x) > 40");
    unguarded("GetType(x) <= 40");
    unguarded("GetType(x) + 40");
    unguarded("40 < x.GetType()");
    // A function tests what it is declared to: the form it is called on,
    // or the one it is called with.
    unguarded("x.IsReference()");
    unguarded("x.IsBaseForm()");
    unguarded("IsActor(x)");
}

#[test]
fn a_branch_that_can_not_be_proves_nothing() {
    // An actor is a reference, so that no actor is left where it is none.
    let probes = fn_probes(&in_fn(
        "ref x; if (x.IsActor()) { if (IsBaseForm(x)) { probe(x); x.GetDead(); } probe(x); }",
    ));
    assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[1].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(errors("ref x; if (x.IsActor()) { if (IsBaseForm(x)) { x.GetDead(); } }"), []);
}

#[test]
fn a_variable_that_one_branch_narrows_is_still_narrowed_after_both() {
    let stmts = "ref x; ref y; if (x.IsActor()) { if (c) { x = y; } probe(x); } probe(x);";
    let probes = fn_probes(&in_fn(stmts));
    // It is any form again, by what the flow says and no declaration.
    assert_eq!(probes[0], (Ty::ref_().or_nothing(), false));
    assert_eq!(probes[1], (Ty::ref_().or_nothing(), true));

    // The same goes for what it might be after them.
    let stmts = "ref l = fn () -> 1; ref x; if (c) { if (!x.IsActor()) { return; } } else { x = \
                 l; } probe(x);";
    let either = fn_probes(&in_fn(stmts));
    assert_eq!(either[0], (Ty::forms(form_sets::ACTOR).union(&lambda()), false));
}

#[test]
fn a_function_is_of_the_references_that_the_table_has_for_it() {
    // What is no actor has no combat to be in, and is still disabled like
    // any other reference.
    assert_eq!(errors("ref x; if (!x.IsActor()) { x.Disable(); x.GetDisabled(); }"), []);
    let said = errors("ref x; if (!x.IsActor()) { x.IsInCombat(); }");
    assert_eq!(said.len(), 1, "{said:?}");
    assert_eq!(errors("ref x; if (x.IsActor()) { x.IsInCombat(); x.Disable(); }"), []);
}

#[test]
fn a_variable_that_is_true_holds_something() {
    // The matched value is whatever the function returns, which might be
    // nothing.
    let stmts = "ref g = fn () { if (c) { return 1; } }; match (g()) { v: v -> { probe(v); } w: \
                 !w -> { probe(w); } u: u == 1 -> { probe(u); } _ -> {} }";
    let probes = probes(&in_fn(stmts));
    let maybe = Ty::number().union(&Ty::void());
    assert_eq!(probes.iter().map(|x| &x.0).collect_vec(), [&Ty::number(), &maybe, &maybe]);
}
