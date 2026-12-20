//! Where a value is known as the literal that it is, and where it is widened.

use super::*;

#[test]
fn flow_types_keep_literals() {
    let probes = probes(&in_fn(
        "probe(\"Map\"); probe(1); probe(true); probe(\"\"); string x; probe(\"a${x}\");",
    ));
    assert_eq!(probes[0].0, Ty::string_lit("map"));
    assert_eq!(probes[1].0, Ty::number_lit(1.0));
    assert_eq!(probes[2].0, Ty::bool_lit(true));
    assert_eq!(probes[3].0, Ty::string_lit(""));
    assert_eq!(probes[4].0, Ty::string());
}

#[test]
fn variables_keep_literals_until_they_change() {
    let probes = probes(&in_fn(
        "string s = \"a\"; probe(s); if (c) { s = \"b\"; } probe(s); s = GetFoo(); probe(s); int \
         i = 0; while (c) { i += 1; } probe(i);",
    ));
    assert_eq!(probes[0].0, Ty::string_lit("a"));
    assert_eq!(probes[1].0, Ty::string_lit("a").union(&Ty::string_lit("b")));
    assert_eq!(probes[2].0, Ty::string());
    assert_eq!(probes[3].0, Ty::number());
}

#[test]
fn increments_leave_a_number() {
    let probes = probes(&in_fn(
        "int i = 4; probe(i); i++; probe(i); int j = 4; --j; probe(j); for (int k = 0; k < 3; \
         k++) { probe(k); } int m = 4; (m)--; probe(m);",
    ));
    assert_eq!(probes[0].0, Ty::number_lit(4.0));
    assert_eq!(probes[1].0, Ty::number());
    assert_eq!(probes[2].0, Ty::number());
    assert_eq!(probes[3].0, Ty::number());
    assert_eq!(probes[4].0, Ty::number());

    // The slot is 5 by the time it's read, which a weapon can be in.
    let slot = fn_probes(&in_fn("ref rf; int i = 4; i++; probe(rf.GetEquippedObject(i));"));
    assert!(Ty::form(FormType::WEAP).is_subset(&slot[0].0));
}

#[test]
fn bounds_never_hold_literals() {
    for constraint in constraints(&in_fn(
        "x = \"a\"; y = 1; z = true; Foo(\"a\"); w = {\"a\"::1}; v = [\"a\"]; a = x == \"b\";",
    )) {
        let ty = match &constraint {
            Constraint::Lower(ty, _) | Constraint::Upper(_, ty) => ty,
            Constraint::Sub(..) => continue,
        };
        assert_eq!(*ty, ty.widened());
    }
}

#[test]
fn derived_values_widen() {
    let probes = probes(&in_fn(
        "probe(\"a\" + \"b\"); probe(1 + 2); probe(\"abc\"[0]); probe(\"abc\"[0:1]); ref f = fn \
         () -> \"a\"; probe(f);",
    ));
    assert_eq!(probes[0].0, Ty::string());
    assert_eq!(probes[1].0, Ty::number());
    assert_eq!(probes[2].0, Ty::string());
    assert_eq!(probes[3].0, Ty::string());
    assert_eq!(probes[4].0.as_func().unwrap().ret, Ty::string());
}

#[test]
fn generics_widen_literals() {
    assert_eq!(fn_probes(&in_fn("probe(ar_List(\"a\", \"b\"));"))[0].0, Ty::array(Ty::string()));
}
