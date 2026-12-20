//! The type that a variable has at each place of a function.

use super::*;

#[test]
fn assignment_refines_the_declared_type() {
    // A variable takes a function where it is declared, and the one of
    // another variable anywhere.
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x; probe(x); x = l; probe(x); x = GetFoo(); probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
    assert_eq!(probes[1].0, lambda());
    assert_eq!(probes[2].0, Ty::ref_().or_nothing());
}

#[test]
fn converted_values_leave_the_storage_type() {
    assert_eq!(probes(&in_fn("ref x = 5; probe(x);"))[0].0, Ty::ref_().or_nothing());
    assert_eq!(probes(&in_fn("int x = true; probe(x);"))[0].0, Ty::number());
}

#[test]
fn branches_union_afterwards() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x; if (c) { x = l; probe(x); } else { x = GetFoo(); } probe(x);",
    ));
    assert_eq!(probes[0].0, lambda());
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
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
    assert_eq!(probes[0].0, lambda().union(&Ty::string()).or_nothing());
    assert_eq!(probes[1].0, Ty::string().or_nothing());
}

#[test]
fn bodies_start_from_the_declared_type() {
    let probes = probes(
        "name a; ref v; GameMode { ref l = fn () -> 1; v = l; probe(v); } MenuMode { probe(v); }",
    );
    assert_eq!(probes[0].0, lambda());
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
}

#[test]
fn captured_variables_start_from_the_declared_type() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; ref f = fn () { probe(x); x = GetFoo(); }; probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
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
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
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
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
    assert_eq!(probes[2].0, lambda());
    assert_eq!(probes[4].0, Ty::ref_().or_nothing());
}

#[test]
fn calls_forget_what_a_named_function_assigns() {
    // One that a statement declares.
    let in_function = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; fn g() { x = GetFoo(); } probe(x); probe(x);",
    ));
    assert_eq!(in_function[0].0, lambda());
    assert_eq!(in_function[1].0, Ty::ref_().or_nothing());

    // And one of the script, for every block of it.
    let in_script = probes(
        "name a; ref v; fn f() { v = GetFoo(); } GameMode { ref l = fn () -> 1; v = l; probe(v); \
         probe(v); }",
    );
    assert_eq!(in_script[0].0, lambda());
    assert_eq!(in_script[1].0, Ty::ref_().or_nothing());
}

#[test]
fn calls_forget_what_a_variable_of_the_script_holds() {
    // Another script can store in one, and a call might run it: nothing of
    // this script needs to assign the variable for that.
    let probes = probes(
        "name a; ref v; GameMode { ref l = fn () -> 1; v = l; probe(v); probe(v); ref w = l; \
         probe(w); probe(w); }",
    );
    assert_eq!(probes[0].0, lambda());
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
    // A variable of a block is one that only the script stores in.
    assert_eq!(probes[2].0, lambda());
    assert_eq!(probes[3].0, lambda());

    // That goes for what a condition says of the variable.
    let block = |stmts: &str| {
        diagnostics(&format!(
            "name a; ref v; GameMode {{ if (IsReference(v)) {{ return; }} {stmts} }}"
        ))
    };
    assert_eq!(block("v.Disable();").len(), 1);
    assert_eq!(block("FindTarget(); v.Disable();"), []);
    assert_eq!(block("int i = GetSecondsPassed(); v.Disable();"), []);
}

#[test]
fn calls_keep_what_other_functions_only_read() {
    for read in ["if (x == l) {}", "if (!x) {}", "ref y = x;", "probe(x ? 1 : 2);", "x + 1;"] {
        let probes = probes(&in_fn(&format!(
            "ref l = fn () -> 1; ref x = l; ref f = fn () {{ {read} }}; probe(x); probe(x);"
        )));
        assert_eq!(probes[probes.len() - 2].0, lambda(), "{read}");
        assert_eq!(probes[probes.len() - 1].0, lambda(), "{read}");
    }
}

#[test]
fn counting_up_and_down_assigns() {
    for stmt in ["n++;", "n--;", "++n;", "--n;", "n += 1;", "n *= 2;"] {
        let probes =
            probes(&in_fn(&format!("int n = 5; ref f = fn () {{ {stmt} }}; probe(n); probe(n);")));
        assert_eq!(probes[0].0, Ty::number_lit(5.0), "{stmt}");
        // The first `probe` might have called `f`.
        assert_eq!(probes[1].0, Ty::number(), "{stmt}");
    }
    // The variable is a number after it, and no longer the one it was.
    for stmt in ["n++;", "--n;"] {
        let probes = probes(&in_fn(&format!("int n = 5; probe(n); {stmt} probe(n);")));
        assert_eq!(probes[0].0, Ty::number_lit(5.0), "{stmt}");
        assert_eq!(probes[1].0, Ty::number(), "{stmt}");
    }
}

#[test]
fn a_branch_that_is_left_joins_nothing() {
    let after_break = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; while (c) { if (d) { x = GetFoo(); break; } probe(x); }",
    ));
    assert_eq!(after_break[0].0, lambda());
    let after_continue = probes(&in_fn(
        "ref l = fn () -> 1; ref x; while (c) { if (d) { continue; } else { x = l; } probe(x); }",
    ));
    assert_eq!(after_continue[0].0, lambda());
}

#[test]
fn a_join_keeps_what_one_branch_alone_says() {
    // A value is as far to be trusted as the least of what it might be,
    // whichever branch that is from.
    for branches in ["if (c) { x = y; }", "if (c) { } else { x = y; }"] {
        let said = errors(&format!("ref x = GetSelf(); ref y; {branches} int i = x;"));
        assert_eq!(said, [("Cannot convert from ref to number".into(), DeclSource::Bundled)]);
    }
    assert_eq!(errors("ref x; ref y; if (c) { x = y; } int i = x;")[0].1, DeclSource::User);
}
