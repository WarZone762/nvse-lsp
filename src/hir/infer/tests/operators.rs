//! What each operator takes for its operands and makes of them. Every case
//! is what xNVSE's compiler says of the same statements.

use super::*;

/// The variables that the statements of these tests have.
const VARS: &str = "int a = 6; int b = 3; string s = \"a\"; array arr = [1]; ref f; ref g;";

fn accepted(stmts: &str) -> bool {
    errors(&format!("{VARS} {stmts}")).is_empty()
}

/// The type of an expression over [`VARS`].
fn ty(expr: &str) -> Ty {
    fn_probes(&in_fn(&format!("{VARS} probe({expr});")))[0].0.clone()
}

#[test]
fn arithmetic_is_of_numbers() {
    for op in ["-", "/", "%", "^", "|", "&", "<<", ">>"] {
        assert!(accepted(&format!("int x = a {op} b;")), "{op}");
        assert!(accepted(&format!("int x = 6 {op} 3;")), "{op}");
        assert_eq!(ty(&format!("a {op} b")), Ty::number(), "{op}");

        assert!(!accepted(&format!("int x = s {op} 2;")), "{op}");
        assert!(!accepted(&format!("int x = 2 {op} s;")), "{op}");
        assert!(!accepted(&format!("string t = s {op} s;")), "{op}");
        assert!(!accepted(&format!("int x = arr {op} 2;")), "{op}");
        assert!(!accepted(&format!("array x = arr {op} arr;")), "{op}");
        assert!(!accepted(&format!("int x = f {op} 1;")), "{op}");
    }
    // An operand that is wrong has its own error, and is the one to say.
    assert_eq!(errors(&format!("{VARS} int x = s / 2;")), [(
        "Cannot convert from \"a\" to number".into(),
        DeclSource::User
    )]);
    assert_eq!(errors(&format!("{VARS} int x = 2 >> s;")).len(), 1);
}

#[test]
fn a_sum_is_of_two_numbers_or_two_strings() {
    assert!(accepted("int x = a + b; string t = s + s; string u = s + \"b\";"));
    assert_eq!(ty("a + b"), Ty::number());
    assert_eq!(ty("s + s"), Ty::string());

    assert!(!accepted("int x = s + 2;"));
    assert!(!accepted("string t = 2 + s;"));
    assert!(!accepted("int x = arr + 2;"));
    assert!(!accepted("array x = arr + arr;"));
    assert!(!accepted("int x = f + 1;"));
}

#[test]
fn a_string_times_a_number_is_a_string() {
    assert!(accepted("int x = a * b; string t = s * 2; string u = s * a;"));
    // With the number on either side.
    assert!(accepted("string t = 2 * s; string u = a * s;"));
    assert_eq!(ty("a * b"), Ty::number());
    assert_eq!(ty("s * 2"), Ty::string());
    assert_eq!(ty("2 * s"), Ty::string());
    assert_eq!(ty("a * s"), Ty::string());
    // What nothing is known of might be the string, on either side.
    let either = Ty::number().union(&Ty::string());
    assert_eq!(ty("u * 2"), either);
    assert_eq!(ty("2 * u"), either);
    assert_eq!(ty("u * v"), either);
    assert_eq!(ty("u * s"), Ty::string());

    assert!(!accepted("int x = s * 2;"));
    assert!(!accepted("int x = 2 * s;"));
    // Two strings are nothing, which is one error.
    assert_eq!(errors(&format!("{VARS} string t = s * s;")).len(), 1);
    assert!(!accepted("int x = arr * 2;"));
    assert!(!accepted("int x = 2 * arr;"));
    assert!(!accepted("int x = f * 2;"));
}

#[test]
fn an_operator_that_assigns_takes_a_number() {
    for op in ["-=", "*=", "/=", "%=", "^=", "|=", "&="] {
        assert!(accepted(&format!("a {op} 3;")), "{op}");
        assert!(accepted(&format!("a {op} b;")), "{op}");
        assert_eq!(ty(&format!("a {op} b")), Ty::number(), "{op}");
    }
    // The compiler crashes on a string next to `%=`, and has an error for
    // every other one.
    for op in ["-=", "*=", "/=", "^=", "|=", "&="] {
        assert!(!accepted(&format!("s {op} 2;")), "{op}");
        assert!(!accepted(&format!("a {op} \"x\";")), "{op}");
        assert!(!accepted(&format!("s {op} \"x\";")), "{op}");
        assert!(!accepted(&format!("arr {op} 2;")), "{op}");
        assert!(!accepted(&format!("f {op} 1;")), "{op}");
    }
    // A string times a number is one, and `*=` still doesn't take it.
    let said = errors(&format!("{VARS} s *= 2;"));
    assert_eq!(said[0], ("Cannot convert from \"a\" to number".into(), DeclSource::User));
}

#[test]
fn adding_to_a_variable_takes_what_a_sum_does() {
    assert!(accepted("a += 3; a += b; s += \"x\"; s += s;"));
    assert_eq!(ty("a += b"), Ty::number());
    assert_eq!(ty("s += s"), Ty::string());

    assert!(!accepted("s += 1;"));
    assert!(!accepted("a += \"b\";"));
    assert!(!accepted("arr += 2;"));
    assert!(!accepted("f += 1;"));
}

#[test]
fn an_order_is_of_two_numbers_or_two_strings() {
    for op in ["<", "<=", ">", ">="] {
        assert!(accepted(&format!("int x = a {op} 2;")), "{op}");
        assert!(accepted(&format!("int x = s {op} \"b\";")), "{op}");
        assert!(accepted(&format!("int x = true {op} 1;")), "{op}");
        assert_eq!(ty(&format!("a {op} b")), Ty::bool_(), "{op}");
        assert_eq!(ty(&format!("s {op} s")), Ty::bool_(), "{op}");

        assert!(!accepted(&format!("int x = s {op} 2;")), "{op}");
        assert!(!accepted(&format!("int x = 2 {op} s;")), "{op}");
        assert!(!accepted(&format!("int x = arr {op} arr;")), "{op}");
        assert!(!accepted(&format!("int x = arr {op} 1;")), "{op}");
        assert!(!accepted(&format!("int x = arr {op} \"a\";")), "{op}");
        // Forms have none.
        assert!(!accepted(&format!("int x = f {op} 1;")), "{op}");
        assert!(!accepted(&format!("int x = f {op} g;")), "{op}");
        assert!(!accepted(&format!("int x = f {op} \"a\";")), "{op}");

        let said = errors(&format!("{VARS} int x = s {op} 2;"));
        assert_eq!(said.len(), 1, "{op}");
        assert!(said[0].0.starts_with("Invalid operand types "), "{op}: {said:?}");
    }
}

#[test]
fn an_equality_is_of_two_of_a_kind() {
    for op in ["==", "!="] {
        assert!(accepted(&format!("int x = a {op} 2;")), "{op}");
        assert!(accepted(&format!("int x = s {op} \"b\";")), "{op}");
        assert!(accepted(&format!("int x = arr {op} arr;")), "{op}");
        assert!(accepted(&format!("int x = f {op} g;")), "{op}");
        assert!(accepted(&format!("int x = true {op} 1;")), "{op}");
        // A form is a number, and the number of none is 0.
        assert!(accepted(&format!("int x = f {op} 1;")), "{op}");
        assert_eq!(ty(&format!("a {op} b")), Ty::bool_(), "{op}");

        assert!(!accepted(&format!("int x = s {op} 2;")), "{op}");
        assert!(!accepted(&format!("int x = 2 {op} s;")), "{op}");
        assert!(!accepted(&format!("int x = arr {op} 1;")), "{op}");
        assert!(!accepted(&format!("int x = arr {op} \"a\";")), "{op}");
        assert!(!accepted(&format!("int x = f {op} \"a\";")), "{op}");
    }
}

#[test]
fn an_operator_before_a_number_makes_a_number() {
    assert!(accepted("int x = -a; int y = ~a; int z = - -a + ~~a;"));
    assert_eq!(ty("-a"), Ty::number());
    assert_eq!(ty("~a"), Ty::number());
    for op in ["-", "~"] {
        assert!(!accepted(&format!("int x = {op}s;")), "{op}");
        assert!(!accepted(&format!("int x = {op}arr;")), "{op}");
        assert!(!accepted(&format!("int x = {op}f;")), "{op}");
    }
    // Anything is true or not.
    assert!(accepted("int x = !a; int y = !s; int z = !arr; int w = !f;"));
    assert_eq!(ty("!s"), Ty::bool_());
}

#[test]
fn a_number_and_a_ref_count_up_and_down() {
    assert!(accepted("a++; a--; double d = 1.5; d++;"));
    assert_eq!(ty("a++"), Ty::number());
    // A form stays one.
    assert!(accepted("f++; f--; g = f; ref h = f++;"));
    assert_eq!(ty("f++"), Ty::ref_());
    assert!(!accepted("int x = f++;"));

    assert!(!accepted("s++;"));
    assert!(!accepted("s--;"));
    assert!(!accepted("arr++;"));
}

#[test]
fn an_operand_of_an_order_is_what_the_other_one_is() {
    let constraints = constraints(&in_fn(
        "u < \"a\"; v < 1; w <= true; 2 > y; \"b\" >= z; p < q; string s; int n; s > m; n < k;",
    ));
    let upper = |name: &str| {
        let upper = constraints.iter().find_map(|x| match x {
            Constraint::Upper(tv, ty) if *tv == TyVar::global(name) => Some(ty.clone()),
            _ => None,
        });
        upper.unwrap_or_else(|| panic!("no upper bound of '{name}' in {constraints:?}"))
    };
    let (number, string) = (Ty::number(), Ty::string());
    assert_eq!(upper("u"), string);
    assert_eq!(upper("z"), string);
    assert_eq!(upper("m"), string);
    assert_eq!(upper("v"), number);
    assert_eq!(upper("y"), number);
    assert_eq!(upper("k"), number);
    // A boolean is a number.
    assert_eq!(upper("w"), number);
    // Either, where nothing says which.
    assert_eq!(upper("p"), number.union(&string));
    assert_eq!(upper("q"), number.union(&string));
}
