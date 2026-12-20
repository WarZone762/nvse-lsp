//! The types that a loop comes to, and what it does when the passes run out.

use super::*;

#[test]
fn loops_iterate_until_stable() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; while (c) { probe(x); x = GetFoo(); } probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
}

#[test]
fn loops_in_loops_iterate_until_stable() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; while (c) { probe(x); while (c) { probe(x); x = GetFoo(); \
         } } probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
    assert_eq!(probes[2].0, Ty::ref_().or_nothing());
}

#[test]
fn loops_iterate_until_stable_however_deep_in_loops() {
    let (open, close) = ("while (c) {".repeat(30), "}".repeat(30));
    let probes = probes(&in_fn(&format!("ref x = fn () -> 1; {open} probe(x); {close}")));
    assert_eq!(probes[0].0, lambda());
}

/// Loops in loops that take twice the passes with each one: a counter is
/// a literal the first time around, so every loop starts the ones inside
/// it twice with something else.
fn counters(n: usize) -> (String, String) {
    ("for (int i = 0; i < 3; i++) {".repeat(n), "}".repeat(n))
}

#[test]
fn loops_out_of_budget_start_from_the_declared_types() {
    let nested = |n: usize, stmts: &str| {
        let (open, close) = counters(n);
        let decls = "ref x = fn () { return 1; }; string s = \"a\";";
        in_fn(&format!("{decls} {open} {stmts} {close}"))
    };

    assert_eq!(probes(&nested(4, "probe(x);"))[0].0, lambda());
    assert_eq!(probes(&nested(30, "probe(x);"))[0].0, Ty::ref_().or_nothing());

    // The declared types are right as well, and say less.
    for n in [1, 30] {
        assert_eq!(diagnostics(&nested(n, "int j = x(); s = s + \"b\";")), []);
        assert_eq!(diagnostics(&nested(n, "int j = s;")).len(), 1);
    }
}

#[test]
fn loops_out_of_budget_leave_the_loops_before_them_alone() {
    let (open, close) = counters(30);
    let probes = probes(&in_fn(&format!(
        "ref x = fn () -> 1; while (c) {{ probe(x); }} {open} {close} ref y = fn () -> 1; while \
         (c) {{ probe(y); }} ref z = fn () -> 1; probe(z);"
    )));
    assert_eq!(probes[0].0, lambda());
    // The budget is the file's, so the loops after them have none.
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());
    assert_eq!(probes[2].0, lambda());
}

#[test]
fn passes_out_of_budget_leave_the_function_around_them_alone() {
    // Nearly all that a pass walks is the returned value, so that is what
    // the budget runs out in, wherever the loops start.
    let (open, close) = counters(15);
    let value = format!("{}s{}", "(".repeat(150), ")".repeat(150));
    let ret = Ty::string().union(&Ty::void());

    for padding in 0..5 {
        let padding = "c; ".repeat(padding);
        let probes = probes(&in_fn(&format!(
            "ref f = fn () {{ string s = \"a\"; {padding} {open} return {value}; {close} }}; \
             probe(f);"
        )));
        let sig = FunctionSignature { ret: ret.clone(), params: vec![] };
        assert_eq!(probes[0].0, Ty::func(sig));
    }
}

#[test]
fn loops_in_loops_dont_multiply_the_work() {
    // Whatever is between them: these would take 2^30 passes.
    let (open, close) = counters(15);
    for inner in [
        format!("{open} probe(i); {close}"),
        format!("ref f = fn () {{ {open} probe(i); {close} }};"),
        format!("fn g() {{ {open} probe(i); {close} }}"),
    ] {
        assert_eq!(probes(&in_fn(&format!("{open} {inner} {close}")))[0].0, Ty::number());
    }
}

#[test]
fn breaks_reach_the_end_of_the_loop() {
    let probes = probes(&in_fn(
        "ref l = fn () -> 1; ref x = l; for (;;) { if (c) { x = GetFoo(); break; } } probe(x);",
    ));
    assert_eq!(probes[0].0, Ty::ref_().or_nothing());
}

#[test]
fn loops_emit_constraints_once() {
    for stmts in ["while (c) { x = 1; }", "while (c) { for (;;) { while (c) { x = 1; } } }"] {
        let once = constraints(&in_fn(stmts));
        let lowers =
            once.iter().filter(|x| matches!(x, Constraint::Lower(ty, _) if *ty == Ty::number()));
        assert_eq!(lowers.count(), 1, "{stmts}");
    }
}

#[test]
fn what_is_outside_of_a_loop_takes_none_of_the_budget() {
    // More statements than the budget has, and no loop to walk them twice.
    let padding = "c; ".repeat(LOOP_BUDGET);
    let probes = probes(&in_fn(&format!(
        "{padding} ref x = fn () -> 1; while (c) {{ probe(x); }} probe(x);"
    )));
    assert_eq!(probes[0].0, lambda());
    assert_eq!(probes[1].0, lambda());
}
