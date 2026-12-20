//! The type that a variable has at each place of a function.

use super::*;

#[test]
fn assignment_refines_the_declared_type() {
    // A variable takes a function where it is declared, and the one of
    // another variable anywhere.
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x; probe(x); x = l; probe(x); x = GetFoo(); probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_());
    assert_eq!(probes[1].0, lambda());
    assert_eq!(probes[2].0, Ty::ref_());
}

#[test]
fn converted_values_leave_the_storage_type() {
    assert_eq!(probes(&in_fn("ref x = 5; probe(x);"))[0].0, Ty::ref_());
    assert_eq!(probes(&in_fn("int x = true; probe(x);"))[0].0, Ty::number());
}

#[test]
fn branches_union_afterwards() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x; if (c) { x = l; probe(x); } else { x = GetFoo(); } probe(x);",
    ));
    assert_eq!(probes[0].0, lambda());
    assert_eq!(probes[1].0, Ty::ref_());
}

#[test]
fn branches_that_leave_do_not_join() {
    let probes =
        probes(&in_fn("ref l = fn () -> 1; ref x; if (c) { x = l; } else { return; } probe(x);"));
    assert_eq!(probes[0].0, lambda());
}

#[test]
fn bodies_that_can_reach_their_end_also_return_nothing() {
    let probes = probes(&in_fn(
        "ref f = fn () { if (c) { return 1; } }; probe(f); ref g = fn () { if (c) { return 1; } \
         else { return 2; } }; probe(g); ref h = fn () {}; probe(h);",
    ));
    let ret = |i: usize| probes[i].0.as_func().unwrap().ret.clone();
    assert_eq!(ret(0), Ty::number().union(&Ty::void()));
    assert_eq!(ret(1), Ty::number());
    assert_eq!(ret(2), Ty::void());

    let ret = TyVar::global("a").ret().unwrap();
    let lower = Constraint::Lower(Ty::void(), ret);
    assert!(constraints("name a; fn () { if (c) { return 1; } }").contains(&lower));
    assert!(!constraints("name a; fn () { return 1; }").contains(&lower));
}

#[test]
fn returns_leave_block_types_too() {
    let probes = probes(
        "name a; ref v; GameMode { ref l = fn () -> 1; if (c) { v = l; } else { return; } \
         probe(v); }",
    );
    assert_eq!(probes[0].0, lambda());
}

#[test]
fn ternaries_without_a_true_branch_evaluate_to_their_condition() {
    let probes = probes(&in_fn("ref f = fn () -> 1; string s; probe(f ?: s); probe(f ? s : s);"));
    assert_eq!(probes[0].0, lambda().union(&Ty::string()));
    assert_eq!(probes[1].0, Ty::string());
}

#[test]
fn bodies_start_from_the_declared_type() {
    let probes = probes(
        "name a; ref v; GameMode { ref l = fn () -> 1; v = l; probe(v); } MenuMode { probe(v); }",
    );
    assert_eq!(probes[0].0, lambda());
    assert_eq!(probes[1].0, Ty::ref_());
}

#[test]
fn captured_variables_start_from_the_declared_type() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; ref f = fn () { probe(x); x = GetFoo(); }; probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_());
    assert_eq!(probes[1].0, lambda());
}

#[test]
fn calls_forget_what_other_functions_assign() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; ref y = l; ref f = fn () { x = GetFoo(); }; probe(x); \
         probe(x); probe(y); x = l; probe(x);",
    ));
    assert_eq!(probes[0].0, lambda());
    // The first `probe` might have called `f`.
    assert_eq!(probes[1].0, Ty::ref_());
    assert_eq!(probes[2].0, lambda());
    assert_eq!(probes[3].0, lambda());
}

#[test]
fn calls_keep_what_only_this_function_assigns() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; ref f = fn () { ref m = fn () -> 1; probe(x); x = m; \
         probe(0); probe(x); }; probe(0); probe(x);",
    ));
    // The lambda is the only function to assign `x`, so no call changes it
    // under the lambda. One can under the function that declares it.
    assert_eq!(probes[0].0, Ty::ref_());
    assert_eq!(probes[2].0, lambda());
    assert_eq!(probes[4].0, Ty::ref_());
}
