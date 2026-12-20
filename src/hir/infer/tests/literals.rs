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
            Constraint::Sub(..) | Constraint::StoredInRef(..) => continue,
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
    assert_eq!(
        fn_probes(&in_fn("probe(ar_List(\"a\", \"b\"));"))[0].0,
        Ty::array(Ty::string()).or_nothing()
    );
}

#[test]
fn a_number_keeps_every_digit() {
    let probes = probes(&in_fn("probe(16777217); probe(4294967295); probe(0.1); probe(1.5e300);"));
    let shown = probes.iter().map(|x| x.0.to_string()).collect_vec();
    assert_eq!(shown, ["16777217", "4294967295", "0.1", "1.5e300"]);
}

#[test]
fn a_number_without_a_dot_is_32_bits() {
    let most = "a number without a '.' can't be more than 4294967295";
    assert_eq!(said("x = 4294967295 + 0xFFFFFFFF + 2147483648 + 0x80000000;"), [""; 0]);
    assert_eq!(said(&format!("x = 0b{};", "1".repeat(32))), [""; 0]);
    assert_eq!(said("x = 4294967296; y = 0x100000000; z = -4294967296;"), [most; 3]);
    assert_eq!(said(&format!("x = 0b{} + 3b{};", "1".repeat(33), "1".repeat(33))), [most; 2]);
    assert_eq!(said("x = 0x7FFFFFFFFFFFFFFF;"), [most]);
    assert_eq!(covered("x = 1 + 4294967296;"), ["4294967296"]);
    // An exponent and an `f` make no other number of one.
    assert_eq!(said("x = 1e9 + 1e10; y = 4294967296f; z = 1e308;"), [most; 3]);
    // And it is the error of a number that the compiler reads a part of.
    assert_eq!(said("x = 99999999999ab;"), [most]);

    // One with a `.` is as large as a `double`.
    assert_eq!(said("x = 4294967296.0 + 4294967296.5 + 1.5e300;"), [""; 0]);
    // What the parser of the compiler reads alone is as large as it gets.
    let items =
        "#version(\"nvse\", 4294967296) MenuMode::4294967296 { ShowMessage(msg, 4294967296); }";
    assert_eq!(said_of(items), [""; 0]);
    // A call of it that is no statement is one like any other, and so is a
    // statement that calls anything else.
    assert_eq!(said("x = ShowMessage(msg, 4294967296);"), [most]);
    assert_eq!(said("(ShowMessage(msg, 4294967296));"), [most]);
    assert_eq!(said("Foo(4294967296); r.Foo(msg, 4294967296);"), [most; 2]);
    assert_eq!(said("ShowMessage(msg, foo(4294967296));"), [most]);

    let said = published(&mut Database::new(), &in_fn("x = 4294967296;"));
    assert_eq!(said, [(Severity::Error, most.to_string())]);
}
