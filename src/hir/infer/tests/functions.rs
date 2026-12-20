//! The functions of a script as values: a call that has none, and the variable
//! that holds a function.

use super::*;

/// The functions whose calls have no value where one is used among the
/// statements of a function, in the order of the calls, with `->` after
/// one that is declared with it.
fn no_value(stmts: &str) -> String {
    let decls = "ref f = fn () -> 1; ref h = fn () { c = 1; }; ref g = fn (int x) { return x; };";
    let calls = errors(&format!("array t; int i; string s; {decls} {stmts}"));
    let names = calls.into_iter().filter_map(|(msg, source)| {
        let is_arrow = msg.starts_with("xNVSE's compiler has no value for a call of '");
        if !is_arrow && !msg.starts_with("A call of '") {
            return None;
        }
        assert_eq!(source, DeclSource::User);
        let name = msg.split('\'').nth(if is_arrow { 2 } else { 1 }).unwrap();
        Some(format!("{name}{}", if is_arrow { "->" } else { "" }))
    });
    names.collect::<Vec<_>>().join(" ")
}

#[test]
fn a_call_of_a_function_without_a_return_has_no_value() {
    assert_eq!(no_value("i = f();"), "f->");
    assert_eq!(no_value("i = h(); int j = h(); t[0] = h(); i += (h());"), "h h h h");
    assert_eq!(no_value("i = Call(f); i = call(h);"), "f-> h");
    assert_eq!(no_value("ref x; i = x.Call(h); x.Call(g, f());"), "h f->");
    // A `return` without a value is none, and so is the one of a
    // function that a statement declares.
    assert_eq!(no_value("ref k = fn () { if (c) { return; } }; i = k();"), "k");
    assert_eq!(no_value("fn k(int x) { c = x; }; i = k(1);"), "k");
    // A function returns what its first `return` with a value has.
    assert_eq!(no_value("ref k = fn () { return f(); }; i = k();"), "k");
    assert_eq!(no_value("ref k = fn () { if (c) { return h(); } return 1; }; i = k();"), "");
    assert_eq!(no_value("i = g(1);"), "");
}

#[test]
fn a_call_without_a_value_is_no_operand() {
    assert_eq!(no_value("f() + 1; 1 < h(); i == f(); f() && i; i || h();"), "f-> h f-> f-> h");
    assert_eq!(no_value("-f(); !h(); $f(); #h(); *f(); &h();"), "f-> h f-> h f-> h");
    assert_eq!(no_value("s = \"v: ${f()}\"; t = ar_Map(1::f()); t = {\"a\"::h()};"), "f-> f-> h");
    assert_eq!(no_value("i = t[f()]; i = h()[0]; t = t[f():2];"), "f-> h f->");
    assert_eq!(no_value("f() == h();"), "f-> h");
    // What is looked for in an array is anything, and each value of a
    // list is compared with it.
    assert_eq!(no_value("if (i in f()) {} if (h() in [1]) {} if (i in [1, f()]) {}"), "f-> h f->");
    assert_eq!(no_value("if (f() in t) {}"), "");
}

#[test]
fn a_call_without_a_value_is_no_condition() {
    assert_eq!(no_value("if (f()) {} while (h()) {} for (; f();) {}"), "f-> h f->");
    assert_eq!(
        no_value("i = f() ? 1 : 2; i = c ? h() : 1; i = c ? 1 : f(); i = c ?: h();"),
        "f-> h f-> h"
    );
    // Two branches without a value are a `?:` without one.
    assert_eq!(no_value("c ? f() : h();"), "");
    assert_eq!(no_value("i = c ? f() : h();"), "f->");
    assert_eq!(no_value("for (array a in f()) {} for (int j = h(); c;) {}"), "f-> h");
}

#[test]
fn a_call_without_a_value_is_no_argument_of_a_function() {
    assert_eq!(no_value("g(f()); Call(g, h()); f().Kill();"), "f-> h f->");
    // A command might take anything, and so does a variable that is
    // called for what it holds.
    let stmts = "TypeOf(f()); PrintC(\"a\", h()); ref v = c; v(f()); Call(v, h()); u(f());";
    assert_eq!(no_value(stmts), "");
}

#[test]
fn a_call_without_a_value_is_a_statement() {
    assert_eq!(no_value("f(); (h()); Call(f); for (;; h()) {}"), "");
    assert_eq!(no_value("ref k = fn () { return f(); }; k(); ref j = fn () -> h();"), "");
    assert_eq!(no_value("match (f()) { 1 -> {} _ -> {} } ref a = fn () -> t;"), "");
    assert_eq!(no_value("ref a = fn () -> t; for ([int j] in a()) {}"), "");
    // An array has it for its only element, and for all of them.
    assert_eq!(no_value("t = [f()]; t = [f(), h()];"), "");
    assert_eq!(no_value("t = [1, f()]; t = [h(), 1];"), "f-> h");
}

#[test]
fn a_variable_holds_a_function_that_it_is_declared_with() {
    // In parentheses a function is a value like any other, and so is
    // the one of another variable.
    assert_eq!(no_value("ref k = (fn () -> 1); i = k(); ref j = f; i = j();"), "");
    // The compiler is through with a function before it knows it.
    assert_eq!(no_value("ref k = fn (int n) { i = k(n); if (k(1)) {} };"), "");
    assert_eq!(no_value("ref k = fn (int n) { i = k(n); }; i = k(1);"), "k");
    assert_eq!(no_value("{ ref f = fn () { return 1; }; i = f(); } i = f();"), "f->");
}

#[test]
fn a_call_without_a_value_is_said_once() {
    // And not for returning nothing as well.
    assert_eq!(errors("ref h = fn () {}; int i = h();").len(), 1);
    assert_eq!(errors("ref h = fn () {}; if (h() < 1) {} string s = \"${h()}\";").len(), 2);
    assert_eq!(errors("ref f = fn () -> 1; while (c) { while (c) { int i = f(); } }").len(), 1);
    // What the function returns when it runs is still what it is.
    let both = errors("ref f = fn () -> 1; string s = f();");
    assert_eq!(both.len(), 2, "{both:?}");
    assert_eq!(both[0].0, "Cannot convert from number to string");
}

/// The variables among the statements of a function that an `=` has
/// nothing to give, in the order of the text: `holds` for one that is
/// declared with a function, and `takes` for one that is given a
/// function. They are all that is wrong with the statements.
fn functions(stmts: &str) -> String {
    let said = errors(&format!("array t; int c; {stmts}")).into_iter().map(|(msg, source)| {
        assert_eq!(source, DeclSource::User);
        let name = |x: &str| x.split('\'').nth(1).unwrap().to_string();
        if msg.ends_with("holds the function that it is declared with, and can't be assigned to") {
            return format!("{} holds", name(&msg));
        }
        let takes = "A variable takes a function where it is declared, and nowhere else: declare \
                     another one with the function, and assign that to ";
        let rest = msg.strip_prefix(takes).unwrap_or_else(|| panic!("{msg}"));
        format!("{} takes", name(rest))
    });
    said.collect::<Vec<_>>().join(", ")
}

#[test]
fn a_variable_takes_a_function_where_it_is_declared() {
    assert_eq!(functions("ref f; f = fn () { return 1; };"), "f takes");
    assert_eq!(functions("ref f; f = fn () -> 1; if (c) { f = fn () -> 2; }"), "f takes, f takes");
    // A function is one in parentheses, and as the first branch of a
    // `?:`.
    let stmts = "ref f; f = (fn () -> 1); f = c ? fn () -> 1 : fn () -> 2; ref g = f = fn () -> 3;";
    assert_eq!(functions(stmts), "f takes, f takes, f takes");
    // A parameter and a variable of the script are declared like any
    // other one.
    let said = diagnostics("name a; ref v; fn (ref p) { v = fn () -> 1; p = fn () -> 2; }");
    assert_eq!(said.len(), 2, "{said:?}");
    assert!(said[0].0.ends_with("assign that to 'v'") && said[1].0.ends_with("to 'p'"));

    // What is in a variable is a value like any other.
    let stmts =
        "ref g = fn () { return 1; }; ref f; f = g; f = c ? g : f; ref h = f = g; f = Call(g);";
    assert_eq!(functions(stmts), "");
    // An element of an array takes a function, and so does a command.
    let stmts = "t[0] = fn () -> 1; ar_Append(t, fn () -> 2); Call(fn () -> 3);";
    assert_eq!(functions(stmts), "");
    // A name that nothing declares is no variable.
    assert_eq!(functions("u = fn () -> 1;"), "");
}

#[test]
fn only_a_ref_variable_has_a_use_for_a_function() {
    // Any other one has the error of a value that it doesn't take.
    let said = errors("int i; string s; i = fn () -> 1; s = fn () -> 2;");
    assert_eq!(said.len(), 2, "{said:?}");
    assert!(said.iter().all(|x| x.0.starts_with("Cannot convert from fn() -> number to ")));
}

#[test]
fn a_variable_keeps_the_function_that_it_is_declared_with() {
    assert_eq!(
        functions("ref f = fn () -> 1; f = c; f = fn () -> 2; f = u; f = \"a\";"),
        "f holds, f holds, f holds, f holds"
    );
    assert_eq!(
        functions("fn g() { return 1; }; ref h; g = h; g = fn () -> 2;"),
        "g holds, g holds"
    );
    // In another function, too.
    assert_eq!(functions("ref f = fn () -> 1; ref g = fn () { f = c; };"), "f holds");
    assert_eq!(functions("ref f = fn () -> 1; fn g() { if (c) { f = c; } };"), "f holds");

    // In parentheses a function is a value like any other, and so is the
    // one of another variable.
    let stmts = "ref f = (fn () -> 1); f = c; ref g = fn () -> 1; ref h = g; h = c;";
    assert_eq!(functions(stmts), "");
    // Another variable of the name is another one.
    assert_eq!(functions("ref f = fn () -> 1; { ref f; f = c; }"), "");
    // The compiler is through with a function before it knows that the
    // variable holds it.
    assert_eq!(functions("ref f = fn () { f = c; };"), "");
}

#[test]
fn a_function_that_is_no_value_of_a_variable_is_said_once() {
    // And not for being no value that the variable takes.
    assert_eq!(functions("fn g() { return 1; }; g = c; g = t;"), "g holds, g holds");
    // Any other operator has its own error for a `ref`.
    let said = errors("ref f = fn () -> 1; f += 1;");
    assert_eq!(said.len(), 1, "{said:?}");
    assert!(said[0].0.starts_with("Invalid operand types"), "{said:?}");
}
