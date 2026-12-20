//! What the `in` operator takes on each of its sides.

use super::*;

#[test]
fn in_takes_an_array_or_a_list() {
    let decls = "array t; string s; int i;";
    let errors = |stmts: &str| errors(&format!("{decls} {stmts}"));

    assert_eq!(errors("if (i in t) {} if (i not in t) {} if (s in u) {} if (i in ([1])) {}"), []);
    assert_eq!(errors("if (i in [1, 2] && i not in [3]) {} if ((i in t) && (i in t)) {}"), []);
    assert_eq!(errors("int j = (i in t) ? 1 : 2; if (i in (c ? t : u)) {}"), []);

    let msg = |from: &str| (format!("Cannot convert from {from} to array"), DeclSource::User);
    assert_eq!(errors("if (i in s) {}"), [msg("string")]);
    assert_eq!(errors("if (i in 5) {}"), [msg("5")]);
    assert_eq!(errors("if (i not in GetSelf()) {}")[0].1, DeclSource::Bundled);
}

#[test]
fn in_takes_all_that_follows_it() {
    let rest = ": the right side of an 'in' is all that follows it, unless the 'in' and its \
                operands are in parentheses";
    let msg = |from: &str| (format!("Cannot convert from {from} to array{rest}"), DeclSource::User);
    let errors = |stmts: &str| errors(&format!("array t; int i; {stmts}"));

    assert_eq!(errors("if (i in t && i in t) {}"), [msg("bool")]);
    assert_eq!(errors("if (i not in t || i) {}"), [msg("bool")]);
    // The `t ? 1 : 2` that it takes has an array for a condition, too.
    assert_eq!(errors("int j = i in t ? 1 : 2;")[1..], [msg("1 | 2")]);
}

#[test]
fn the_values_of_an_in_list_compare_with_its_left_side() {
    assert_eq!(errors("int i; string s; if (i in [1, i, u]) {} if (s in [\"a\", s]) {}"), []);

    let msg = |a: &str, b: &str| (format!("Invalid operand types {a} and {b}"), DeclSource::User);
    assert_eq!(errors("int i; if (i in [1, \"a\"]) {}"), [msg("number", "\"a\"")]);
    assert_eq!(errors("string s; if (s in [1, 2]) {}"), [msg("string", "1"), msg("string", "2")]);
    assert_eq!(errors("int i; if (i in [1::2]) {}"), [msg("number", "pair<number, number>")]);

    // A name that nothing declares is what it is compared with.
    let constraints = constraints(&in_fn("if (u in [\"a\"]) {}"));
    assert!(constraints.contains(&Constraint::Upper(TyVar::global("u"), Ty::string())));
}

#[test]
fn in_is_a_condition() {
    let probes = probes(&in_fn("array t; probe(1 in t); probe(1 not in [1, 2]);"));
    assert_eq!(probes[0].0, Ty::bool_());
    assert_eq!(probes[1].0, Ty::bool_());
}

#[test]
fn in_takes_no_element_of_an_array() {
    let msg = "An 'in' doesn't take an element of an array for its right side, even one that is \
               an array: put it in an 'array' variable first";
    let element = [(msg.to_string(), DeclSource::User)];
    let errors = |stmts: &str| errors(&format!("array t; array m; int i; {stmts}"));

    assert_eq!(errors("if (i in t[0]) {}"), element);
    assert_eq!(errors("if (i not in m[\"k\"]) {}"), element);
    assert_eq!(errors("if (i in (t[i])) {}"), element);
    assert_eq!(errors("if (i in ([[1], [2]][0])) {}"), element);
    assert_eq!(errors("if (i in (c ? t[0] : t[1])) {}"), element);
    // Whatever is in the array, it is said once.
    assert_eq!(super::errors("array t = [1, 2]; if (1 in t[0]) {}"), element);

    // A slice of an array is an array, and so is an element in a variable.
    assert_eq!(errors("if (i in t[0:1]) {} array e = t[0]; if (i in e) {}"), []);
    // What an element of an element is to the compiler is not known here.
    assert_eq!(errors("if (i in t[0][1]) {} if (i in u[0]) {} if (i in GetFoo()[0]) {}"), []);
}
