//! What a condition says of a form in the branches that it guards.

use super::*;
use crate::hir::constraint::TvProj;

#[test]
fn guards_intersect_and_subtract() {
    let probes =
        fn_probes(&in_fn("ref x; if (x.IsActor()) { probe(x); } else { probe(x); } probe(x);"));
    assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::forms(form_sets::ACTOR)));
    assert_eq!(probes[2].0, Ty::ref_());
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
    assert_eq!(probes[1].0, Ty::ref_().diff(&Ty::form(FormType::WEAP)));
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
