//! What a `for ... in` goes over, with its variable in brackets and without.

use super::*;

const NO_NUMBER: &str = "A 'for ... in' without brackets takes an 'array', a 'string' or a 'ref' \
                         variable, and no number";

#[test]
fn a_loop_variable_without_brackets_is_no_number() {
    let errors = errors("for (int v in t) {} for (double v in t) {} for (bool v in t) {}");
    assert_eq!(errors.len(), 3);
    assert!(errors.iter().all(|x| x.0.starts_with(NO_NUMBER) && x.1 == DeclSource::User));
    assert!(
        errors[1].0.ends_with("'for ([double v] in ...)' is the loop over the values of an array")
    );
    // Whatever the loop goes over.
    let stmts = "array t; string s; for (float v in t) {} for (int v in s) {} for (int v in 5) {}";
    assert_eq!(super::errors(stmts).iter().filter(|x| x.0.starts_with(NO_NUMBER)).count(), 3);

    assert_eq!(super::errors("for ([int v] in t) {} for ([int k, float v] in t) {}"), []);
}

#[test]
fn a_loop_variable_without_brackets_goes_over_its_own_type() {
    let decls = "array t; string s; ref rf;";
    let errors = |stmts: &str| errors(&format!("{decls} {stmts}"));

    let stmts = "for (array i in t) {} for (string c in s) {} for (ref i in rf) {}";
    assert_eq!(errors(stmts), []);
    // An element of an array is whatever is in the array, and so is a
    // name that nothing declares.
    let stmts = "for (array i in t[0]) {} for (string c in t[0]) {} for (ref i in t[0]) {}";
    assert_eq!(errors(stmts), []);
    assert_eq!(errors("for (array i in u) {} for (string c in v) {} for (ref i in w) {}"), []);

    let msg =
        |from: &str, to: &str| (format!("Cannot convert from {from} to {to}"), DeclSource::User);
    assert_eq!(errors("for (string c in t) {}"), [msg("array", "string")]);
    assert_eq!(errors("for (ref i in t) {}"), [msg("array", "ref")]);
    assert_eq!(errors("for (array i in s) {}"), [msg("string", "array")]);
    assert_eq!(errors("for (ref i in s) {}"), [msg("string", "ref")]);
    assert_eq!(errors("for (array i in rf) {}"), [msg("ref", "array")]);
    assert_eq!(errors("for (string c in rf) {}"), [msg("ref", "string")]);
    // What a command returns is as its declaration has it.
    assert_eq!(errors("for (array i in GetSelf()) {}")[0].1, DeclSource::Bundled);
}

#[test]
fn a_loop_variable_without_brackets_bounds_what_it_goes_over() {
    let constraints = constraints(&in_fn("for (string c in u) {} for (array i in v) {}"));
    assert!(constraints.contains(&Constraint::Upper(TyVar::global("u"), Ty::string())));
    assert!(constraints.contains(&Constraint::Upper(TyVar::global("v"), Ty::any_array())));
}

#[test]
fn variables_in_brackets_go_over_an_array() {
    let msg = |from: &str| (format!("Cannot convert from {from} to array"), DeclSource::User);
    let errors = |stmts: &str| errors(&format!("array t; string s; ref rf; int i; {stmts}"));
    // NVSE compiles each of these, and has an error for it in place of
    // the loop when it runs.
    assert_eq!(errors("for ([int j] in s) {}"), [msg("string")]);
    assert_eq!(errors("for ([ref x] in rf) {}"), [msg("ref")]);
    assert_eq!(errors("for ([int k, int v] in 5) {}"), [msg("5")]);
    assert_eq!(errors("for ([_, string c] in \"abc\") {}"), [msg("\"abc\"")]);

    assert_eq!(errors("for ([int j] in t) {} for ([int k, _] in [1, 2]) {}"), []);
    assert_eq!(errors("for ([int j] in u) {} for ([string k, int v] in GetFoo()) {}"), []);
    // Without them, a string has characters and a container items.
    assert_eq!(errors("for (string c in s) {} for (ref x in rf) {}"), []);

    let constraints = constraints(&in_fn("for ([int j] in u) {}"));
    assert!(constraints.contains(&Constraint::Upper(TyVar::global("u"), Ty::any_array())));
}
