//! The type parameters of a signature, and what a call has for them.

use super::*;

/// The flow types passed to `probe` in the statements of a function that
/// knows the commands, and the functions of some signatures.
fn generic_probes(signatures: &[&str], stmts: &str) -> Vec<Ty> {
    let mut db = generic_db(signatures);
    probes_db(&mut db, &in_fn(stmts)).into_iter().map(|x| x.0).collect()
}

fn generic_db(signatures: &[&str]) -> Database {
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", false);
    for decl in decl::parse_signatures(signatures) {
        db.add_test_fn(source, decl);
    }
    db
}

/// A database that knows the commands, and has a form for each of some
/// signatures that is the function of it. A command is no value, and no
/// script declares a signature, so such a form is what stands for a function
/// with type parameters that a variable can hold.
fn function_db(signatures: &[&str]) -> Database {
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", false);
    for decl in decl::parse_signatures(signatures) {
        assert!(db.global(&decl.name, NamePos::Callee).is_none(), "{} is taken", decl.name);
        db.add_form(source, decl.name.clone(), decl.ty());
    }
    db
}

/// The flow types passed to `probe` in the statements of a function that
/// knows the [functions](function_db) of some signatures.
fn function_probes(signatures: &[&str], stmts: &str) -> Vec<Ty> {
    let mut db = function_db(signatures);
    probes_db(&mut db, &in_fn(stmts)).into_iter().map(|x| x.0).collect()
}

/// What the checker says of the statements of such a function.
fn generic_errors(signatures: &[&str], stmts: &str) -> Vec<String> {
    said(generic_db(signatures), stmts)
}

/// What the checker says of the statements of a function that knows the
/// [functions](function_db) of some signatures.
fn function_errors(signatures: &[&str], stmts: &str) -> Vec<String> {
    said(function_db(signatures), stmts)
}

fn said(mut db: Database, stmts: &str) -> Vec<String> {
    let file_id = add_doc(&mut db, "test", &in_fn(stmts));
    for _ in db.analyze_workspace() {}
    db[file_id].type_diagnostics.iter().map(|x| x.msg.clone()).collect()
}

#[test]
fn a_returned_type_has_what_the_arguments_are_for_its_parameters() {
    let signatures = [
        "Nest<T>(T) -> array<array<T>>",
        "Both<T>(T) -> pair<T, T>",
        "Later<T>(T) -> fn() -> T",
        "Or<T>(T) -> T|string",
        "First<T>(array<T>) -> T",
    ];
    let probes = generic_probes(
        &signatures,
        "probe(Nest(1)); probe(Both(\"a\")); probe(Later(1)); probe(Or(1)); probe(First([1]));",
    );
    assert_eq!(probes[0], Ty::array(Ty::array(Ty::number())).or_nothing());
    assert_eq!(probes[1], Ty::pair(Ty::string(), Ty::string()));
    assert_eq!(probes[2].as_func().unwrap().ret, Ty::number());
    assert_eq!(probes[3], Ty::number().union(&Ty::string()));
    // The elements of a literal are known where they are stored.
    assert_eq!(probes[4], Ty::Any);
}

#[test]
fn a_parameter_that_no_argument_is_passed_for_is_all_that_it_can_be() {
    let signatures = ["Make<T: number|string>() -> array<T>", "Opt<T>(T?) -> T"];
    let probes = generic_probes(&signatures, "probe(Make()); probe(Opt()); probe(Opt(1));");
    assert_eq!(probes[0], Ty::array(Ty::number().union(&Ty::string())).or_nothing());
    assert_eq!(probes[1], Ty::Any);
    assert_eq!(probes[2], Ty::number());
}

#[test]
fn an_argument_is_within_the_bound_of_its_parameter() {
    let signatures = ["Num<T: number|string>(T) -> T"];
    assert_eq!(generic_errors(&signatures, "Num(1); Num(\"a\"); Num(x); int i; Num(i);"), [""; 0]);
    assert_eq!(generic_errors(&signatures, "Num([1]);"), [
        "Cannot convert from array<any> to number | string"
    ]);
    assert_eq!(generic_probes(&signatures, "probe(Num(\"a\"));"), [Ty::string()]);
}

#[test]
fn a_type_parameter_takes_every_argument() {
    // What a call has for a parameter is no bound of the arguments.
    let signatures = ["Same<T>(T, T) -> T", "Put<T>(array<T>, T)"];
    assert_eq!(
        generic_errors(&signatures, "Same(1, \"a\"); array a = [1]; Put(a, \"a\");"),
        [""; 0]
    );
    let probes = generic_probes(&signatures, "probe(Same(1, \"a\"));");
    assert_eq!(probes[0], Ty::number().union(&Ty::string()));
}

#[test]
fn the_kind_of_an_array_is_the_one_of_its_key() {
    let signatures = ["Flip<K, V>(map<K, V>) -> map<K, K>"];
    let probes = generic_probes(
        &signatures,
        "probe(Flip({\"a\"::1})); probe(Flip({1::\"a\"})); probe(Flip([1])); probe(Flip(x));",
    );
    assert_eq!(probes[0], Ty::string_map(Ty::string()).or_nothing());
    assert_eq!(probes[1], Ty::map(Ty::number()).or_nothing());
    assert_eq!(probes[2], Ty::array(Ty::number()).or_nothing());
    // An array of no known kind is one of any.
    assert_eq!(probes[3], Ty::any_array().or_nothing());
}

#[test]
fn a_type_that_goes_by_a_type_parameter_is_the_one_of_the_arm_of_the_argument() {
    let signatures = ["Foo<T>(T) -> match T { number => number, string => string, _ => ref }"];
    let probes = generic_probes(
        &signatures,
        "probe(Foo(1)); probe(Foo(\"\")); ref rf = y; probe(Foo(rf)); probe(Foo(y));",
    );
    assert_eq!(probes[0], Ty::number());
    assert_eq!(probes[1], Ty::string());
    assert_eq!(probes[2], Ty::ref_().or_nothing());
    // A value that nothing is known of might be of any arm.
    assert_eq!(probes[3], Ty::number().union(&Ty::string()).union(&Ty::ref_()));
}

#[test]
fn an_arm_is_of_what_the_arms_before_it_left() {
    let signatures = ["Foo<T: number>(T, string) -> match T { 1 => bool, 2 => string, _ => ref }"];
    let probes = generic_probes(
        &signatures,
        "probe(Foo(c ? 1 : 2, \"\")); string s; probe(Foo(c ? 1 : 2, s)); probe(Foo(y, \"\")); \
         probe(Foo(3, \"\"));",
    );
    let (first, second) = (Ty::bool_(), Ty::string());
    assert_eq!(probes[0], first.union(&second));
    assert_eq!(probes[1], first.union(&second));
    assert_eq!(probes[2], first.union(&second).union(&Ty::ref_()));
    assert_eq!(probes[3], Ty::ref_().or_nothing());
}

#[test]
fn no_arm_is_reached_after_one_that_takes_all_that_is_left() {
    let signatures = [r#"Foo<T>(T) -> match T { "a" => number, string => bool, string => ref }"#];
    let probes = generic_probes(
        &signatures,
        "probe(Foo(\"a\")); probe(Foo(\"b\")); string s = y; probe(Foo(s)); probe(Foo(y));",
    );
    assert_eq!(probes[0], Ty::number());
    assert_eq!(probes[1], Ty::bool_());
    assert_eq!(probes[2], Ty::number().union(&Ty::bool_()));
    assert_eq!(probes[3], Ty::number().union(&Ty::bool_()).union(&Ty::ref_()));
}

#[test]
fn a_variable_that_holds_nothing_is_of_the_arm_of_its_kind() {
    let signatures = ["Foo<T>(T) -> match T { number => number, string => string, _ => bool }"];
    let probes = generic_probes(&signatures, "string s; probe(Foo(s)); ref rf; probe(Foo(rf));");
    assert_eq!(probes[0], Ty::string());
    assert_eq!(probes[1], Ty::bool_());
}

#[test]
fn a_value_that_the_parameter_cannot_be_is_of_no_arm() {
    let signatures = [r#"Foo<K: string>(K) -> match K { "a" => number, _ => string }"#];
    let errors = generic_errors(&signatures, "Foo(1); Foo(\"a\"); Foo(\"b\"); Foo(y);");
    assert_eq!(errors, ["Cannot convert from 1 to string"]);
    let probes = generic_probes(&signatures, "probe(Foo(1)); probe(Foo(\"b\"));");
    assert_eq!(probes[0], Ty::number().union(&Ty::string()));
    assert_eq!(probes[1], Ty::string());
}

#[test]
fn an_arm_has_what_the_arguments_are_for_the_other_parameters() {
    let signatures = [
        "Wrap<K, V>(K, V) -> match K { number => array<V>, _ => V }",
        "Key<K, V>(map<K, V>) -> match K { number => \"n\", string => \"s\" }",
    ];
    let probes = generic_probes(
        &signatures,
        "probe(Wrap(1, \"a\")); probe(Wrap(\"k\", \"a\")); probe(Wrap(y, 2)); \
         probe(Key(ar_Construct(\"stringmap\"))); probe(Key([1]));",
    );
    assert_eq!(probes[0], Ty::array(Ty::string()).or_nothing());
    assert_eq!(probes[1], Ty::string());
    assert_eq!(probes[2], Ty::array(Ty::number()).union(&Ty::number()));
    assert_eq!(probes[3], Ty::string_lit("s"));
    assert_eq!(probes[4], Ty::string_lit("n"));
}

#[test]
fn a_type_that_goes_by_a_type_parameter_bounds_no_more_than_the_parameter_does() {
    let signatures = [r#"Foo<K: string>(K) -> match K { "a" => number, _ => string }"#];
    assert_eq!(
        generic_errors(&signatures, "x = Foo(y); string s = Foo(z); int i = Foo(z);"),
        [""; 0]
    );
}

#[test]
fn a_generic_function_is_called_as_a_value() {
    // A function keeps its type parameters where a variable holds it.
    let probes = function_probes(
        &["Filled<T>(number, T) -> array<T>"],
        "probe(call(Filled, 2, 1)); ref f = Filled; probe(call(f, 2, \"a\")); probe(f(2, \"a\")); \
         probe(Filled(2, true));",
    );
    assert_eq!(probes[0], Ty::array(Ty::number()).or_nothing());
    assert_eq!(probes[1], Ty::array(Ty::string()).or_nothing());
    assert_eq!(probes[2], Ty::array(Ty::string()).or_nothing());
    assert_eq!(probes[3], Ty::array(Ty::bool_()).or_nothing());
}

#[test]
fn a_function_that_is_called_as_a_value_goes_by_its_type_parameter_too() {
    let made = r#"Made<K: string>(K) -> match K {
        "array" => array<any>,
        "map" => map<number, any>,
        "stringmap" => map<string, any>,
        _ => array<any>,
    }"#;
    let probes = function_probes(
        &[made],
        "probe(call(Made, \"map\")); ref f = Made; probe(f(\"stringmap\")); probe(f(y));",
    );
    assert_eq!(probes[0], Ty::map(Ty::Any).or_nothing());
    assert_eq!(probes[1], Ty::string_map(Ty::Any).or_nothing());
    assert_eq!(probes[2], Ty::any_array().or_nothing());
}

#[test]
fn a_value_takes_the_rest_of_the_arguments_like_its_function_does() {
    // Every argument is passed for the type parameter, and not the first
    // alone.
    let signatures = ["Listed<T>(T...) -> array<T>", "Sum(number, number...) -> number"];
    let stmts = "string s = call(Listed, 1, \"s\")[1] + \"x\"; ref f = Listed; string t = f(1, \
                 \"s\")[1] + \"x\";";
    assert_eq!(function_errors(&signatures, stmts), [""; 0]);
    let probes = function_probes(
        &signatures,
        "probe(call(Listed, 1, \"s\")); probe(Listed(1, \"s\")); ref f = Listed; probe(f());",
    );
    let both = Ty::array(Ty::number().union(&Ty::string())).or_nothing();
    assert_eq!(probes[0], both);
    assert_eq!(probes[1], both);
    assert_eq!(probes[2], Ty::array(Ty::Any).or_nothing());

    // An argument that the rest takes is checked like one of a command.
    let stmts = "ref f = Sum; f(1, 2, 3); f(1, \"a\"); call(Sum, 1, 2, \"b\");";
    assert_eq!(function_errors(&signatures, stmts), [
        "Cannot convert from \"a\" to number",
        "Cannot convert from \"b\" to number"
    ]);
}

#[test]
fn a_type_parameter_might_be_an_array_of_any_kind() {
    let owner = ParamOwner::Command("f".into());
    let t = Ty::param(TyParam { owner, name: "T".into(), bound: Ty::Any });
    let or_array = t.union(&Ty::array(Ty::number()));
    assert_eq!(element_of(&ExprTy::from(or_array.clone())).ty, Ty::Any);
    assert_eq!(subscript_key(&or_array), Ty::number().union(&Ty::string()));
    assert_eq!(subscript_key(&t), Ty::number().union(&Ty::string()));
}
