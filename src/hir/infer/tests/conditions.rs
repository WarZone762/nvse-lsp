//! What the compiler takes a condition for, which is what it compares as one.

use super::*;

#[test]
fn conditions_and_bool_params_accept_any_value() {
    assert_eq!(
        errors(
            "array a; string s; ref rf; if (a) {} if (s) {} else if (\"x\") {} Assert(a); \
             Assert(s); Assert(rf); match (rf) { n: s -> {} }"
        ),
        []
    );
}

#[test]
fn a_loop_and_a_ternary_compare_their_condition() {
    let msg = |of: &str, what: &str| {
        let rest = "unlike the one of an 'if', it takes a number or a form";
        (format!("The condition of {of} can't be {what}: {rest}"), DeclSource::User)
    };
    let decls = "array t; string s; ref rf; int i; double d;";
    let errors = |stmts: &str| errors(&format!("{decls} {stmts}"));

    assert_eq!(errors("while (s) {}"), [msg("a 'while'", "a string")]);
    assert_eq!(errors("while (t) {}"), [msg("a 'while'", "an array")]);
    assert_eq!(errors("for (int j = 0; s; j += 1) {}"), [msg("a 'for'", "a string")]);
    assert_eq!(errors("for (; t;) {}"), [msg("a 'for'", "an array")]);
    assert_eq!(errors("i = s ? 1 : 2;"), [msg("a '?:'", "a string")]);
    assert_eq!(errors("t = t ?: t;"), [msg("a '?:'", "an array")]);

    let stmts = "while (i) {} while (d) {} while (rf) {} while (true) {} while (null) {} for (; \
                 rf;) {} for (;;) {} i = rf ? 1 : 2; i = i ?: 2;";
    assert_eq!(errors(stmts), []);
    // What is made of a string or an array is neither.
    let stmts = "while (!s) {} while (s != \"\") {} while (i in t) {} i = t == t ? 1 : 2;";
    assert_eq!(errors(stmts), []);
}

#[test]
fn a_condition_is_what_the_compiler_takes_it_for() {
    let is_string = |stmts: &str| {
        let errors = errors(&format!("array t; string s; int i; {stmts}"));
        let string = errors.iter().filter(|x| x.0.ends_with("a number or a form"));
        string.inspect(|x| assert!(x.0.contains("can't be a string"), "{}", x.0)).count() == 1
    };
    assert!(is_string("while (\"a\") {}"));
    assert!(is_string("while (\"a${i}\") {}"));
    assert!(is_string("while ((s)) {}"));
    assert!(is_string("while ($i) {}"));
    // A `?:` is what its first branch is.
    assert!(is_string("while (i ? s : \"b\") {}"));
    assert!(!is_string("while (i ? 1 : s) {}"));

    let is_array = |stmts: &str| {
        let errors = errors(&format!("array t; int i; {stmts}"));
        errors.iter().filter(|x| x.0.contains("can't be an array")).count() == 1
    };
    assert!(is_array("while ([1]) {}"));
    assert!(is_array("while ({\"a\"::1}) {}"));
    // A slice of an array is an array, and an element of it is anything.
    assert!(is_array("while (t[0:1]) {}"));
    assert!(!is_array("while (t[0]) {}"));
    assert!(!is_array("while (t[0][1:2]) {}"));
    assert!(!is_array("while (*t) {}"));
    // A string has strings for characters.
    assert!(is_string("while (s[0]) {}"));
    assert!(is_string("while (s[0:1]) {}"));

    // What evaluates to a string is none to the compiler: an element, a
    // variable of another script and a name that nothing declares.
    let stmts =
        "array t = [\"a\"]; while (t[0]) {} while (q.x) {} while (u) {} u = \"a\"; q.x = \"a\";";
    assert_eq!(errors(stmts), []);
    // And the matched value of an arm is no variable of its name.
    assert_eq!(errors("string s; match (x) { s: s == \"a\" -> { while (s) {} } }"), []);
    assert_eq!(errors("string s; { int s; while (s) {} }"), []);
}

/// The conditions among the statements of a function that are no number
/// and no form to the compiler, each as what it is and what that rests
/// on. They are all that is wrong with the statements.
fn compared(stmts: &str) -> Vec<(&'static str, DeclSource)> {
    let decls = "array t; string s; ref rf; int i;";
    let conds = errors(&format!("{decls} {stmts}")).into_iter().map(|(msg, source)| {
        assert!(msg.ends_with("a number or a form"), "{msg}");
        (if msg.contains("can't be a string") { "string" } else { "array" }, source)
    });
    conds.collect()
}

const STRING: (&str, DeclSource) = ("string", DeclSource::User);

const ARRAY: (&str, DeclSource) = ("array", DeclSource::User);

#[test]
fn a_logical_operator_is_what_its_right_side_is() {
    assert_eq!(compared("while (i && s) {}"), [STRING]);
    assert_eq!(compared("while (rf || t) {}"), [ARRAY]);
    assert_eq!(
        compared("while (i == 1 && s) {} while (!i && s) {} while (1 && \"a\") {}"),
        [STRING; 3]
    );
    assert_eq!(compared("while (i && rf && s) {} while (s && (i || s)) {}"), [STRING; 2]);
    assert_eq!(compared("i = (i && s) ? 1 : 2; for (; i || t;) {}"), [STRING, ARRAY]);

    assert_eq!(compared("while (s && i) {} while (t || rf) {} while (s && t && i) {}"), []);
    // It is a boolean with a side that is anything to the compiler: a
    // variable of another script, or a name that nothing declares.
    assert_eq!(compared("while (q.x && s) {} while (u && s) {} while (i && u) {}"), []);
    // An element is that to the compiler of the editor alone.
    assert_eq!(compared("while (t[0] && s) {} while (*t && s) {} while (s && t[0]) {}"), []);
}

#[test]
fn strings_add_up_to_a_string() {
    assert_eq!(compared("while (s + \"a\") {} while (\"a\" + $i) {}"), [STRING; 2]);
    // An element is taken for one next to one.
    assert_eq!(compared("while (s + t[0]) {} while (t[0] + s) {}"), [STRING; 2]);
    assert_eq!(compared("while (i + 1) {} while (t[0] + t[1]) {} while (u + s) {}"), []);
}

#[test]
fn an_assignment_is_what_its_variable_is() {
    assert_eq!(compared("while (s = \"a\") {} while ((s += \"b\")) {}"), [STRING; 2]);
    assert_eq!(compared("while (t = u) {} i = (t = u) ? 1 : 2;"), [ARRAY; 2]);
    assert_eq!(compared("while (i = 1) {} while (i += 1) {} while (rf = u) {}"), []);
    assert_eq!(compared("while (t[0] = \"a\") {} while (q.x = \"a\") {}"), []);
}

#[test]
fn an_operator_makes_the_same_of_any_operand() {
    // A box is an array, and what is in one is anything.
    assert_eq!(compared("while (&i) {} while (&s) {}"), [ARRAY; 2]);
    assert_eq!(compared("while (*t) {} while (*u) {} while (-i) {} while (#s) {}"), []);
    assert_eq!(compared("while ($t) {} while ($u) {}"), [STRING; 2]);

    let element = "An 'in' doesn't take an element of an array for its right side";
    let said = errors("array t; int i; if (i in *t) {} if (i in *u) {} if (i in *t[0]) {}");
    assert_eq!(said.len(), 3);
    assert!(said.iter().all(|x| x.0.starts_with(element)), "{said:?}");
    assert_eq!(errors("int i; string s; if (i in &i) {} if (i in &s) {}"), []);
}

#[test]
fn a_call_is_what_its_command_returns() {
    assert_eq!(compared("while (TypeOf(i)) {} while (rf.GetName()) {}"), [STRING; 2]);
    assert_eq!(compared("while (ar_List(1)) {} for (; ar_Keys(t);) {}"), [ARRAY; 2]);
    assert_eq!(compared("i = typeof(i) ? 1 : 2; while ((TypeOf(i))[0]) {}"), [STRING; 2]);
    assert_eq!(compared("while (i && TypeOf(i)) {} while (GetSelf() && s) {}"), [STRING; 2]);
    // A number, a form, and what is anything to the compiler.
    let stmts = "while (GetSecondsPassed()) {} while (GetSelf()) {} while (ar_Find(1, t)) {} \
                 while (ar_First(t)) {} while (ar_List(1)[0]) {} while (TypeOf(i) && i) {} while \
                 (ar_Find(1, t) && s) {}";
    assert_eq!(compared(stmts), []);

    // A plugin says what its commands return, and might say something
    // else where the script is compiled.
    let plugin = [("string", DeclSource::Bundled)];
    assert_eq!(compared("while (GetTimeStamp()) {}"), plugin);
    assert_eq!(compared("while (i && GetTimeStamp()) {}"), plugin);

    let element = "An 'in' doesn't take an element of an array for its right side";
    let said = errors("int i; if (i in GetRefs()[0]) {} if (i in GetRefs()) {}");
    assert_eq!(said.len(), 1);
    assert!(said[0].0.starts_with(element), "{said:?}");
}

#[test]
fn a_script_is_called_for_anything() {
    let mut db = Database::new();
    db.load_functions();
    add_doc(&mut db, "lib", "name TypeOf; fn () { return \"a\"; }");
    // The script is what the name is called as, and the command what a
    // reference is called with.
    let text = in_fn("ref rf; while (TypeOf(1)) {} while (rf.TypeOf()) {}");
    let said = published(&mut db, &text);
    assert_eq!(said.len(), 1, "{said:?}");
    assert!(said[0].1.contains("can't be a string"), "{said:?}");
}

#[test]
fn a_function_is_called_for_what_it_returns_first() {
    let f = "ref f = fn () { return \"a\"; };";
    assert_eq!(compared(&format!("{f} while (f()) {{}} while (call(f)) {{}}")), [STRING; 2]);
    assert_eq!(compared(&format!("{f} i = f() ? 1 : 2; while (i && Call(f)) {{}}")), [STRING; 2]);
    assert_eq!(compared(&format!("{f} while (rf.Call(f)) {{}}")), [STRING]);
    assert_eq!(compared("fn g(int x) { return [x]; }; while (g(1)) {}"), [ARRAY]);
    assert_eq!(compared("ref f = fn () { string a = \"a\"; return a; }; while (f()) {}"), [STRING]);
    assert_eq!(compared("ref f = fn () { return TypeOf(1); }; while (f()) {}"), [STRING]);

    // In the order of the text, wherever the `return` is, and with a
    // value.
    let first = |stmts: &str| compared(&format!("ref f = fn () {{ {stmts} }}; while (f()) {{}}"));
    assert_eq!(first("if (c) { return \"a\"; } return \"b\";"), [STRING]);
    assert_eq!(first("if (c) { c = 1; } else { return \"a\"; } return \"b\";"), [STRING]);
    assert_eq!(first("for (int j = 0; j < 3; j++) { return \"a\"; } return \"b\";"), [STRING]);
    assert_eq!(first("match (c) { 1 -> { return [1]; } _ -> { return [2]; } }"), [ARRAY]);
    assert_eq!(first("if (c) { return; } return \"a\";"), [STRING]);
    assert_eq!(first("return 1;"), []);
    // A function in it returns for itself.
    assert_eq!(first("ref g = fn () { return \"a\"; }; return 1;"), []);
    assert_eq!(first("ref g = fn () { return \"a\"; }; return g();"), [STRING]);

    let element = "An 'in' doesn't take an element of an array for its right side";
    let said =
        errors("ref f = fn () { return [[1]]; }; int i; if (i in f()[0]) {} if (i in f()) {}");
    assert_eq!(said.len(), 1);
    assert!(said[0].0.starts_with(element), "{said:?}");
}

#[test]
fn a_variable_is_called_for_anything_unless_it_is_declared_with_a_function() {
    // A function in parentheses is a value like any other, and so is one
    // that the variable is given later, which is no script that compiles.
    assert_eq!(compared("ref f = (fn () { return \"a\"; }); while (f()) {}"), []);
    assert_eq!(compared("ref f = u; while (f()) {} while (call(f)) {} while (call(u)) {}"), []);
    // Another variable of the name is another one.
    let stmts = "ref f = fn () { return \"a\"; }; { ref f = fn () { return 1; }; while (f()) {} }";
    assert_eq!(compared(stmts), []);
}

#[test]
fn a_function_that_returns_an_element_is_called_for_one() {
    let decls = "array t; int i; ref rf; ref f = fn () { return t[0]; };";
    let said = |stmts: &str| errors(&format!("{decls} {stmts}"));
    let msg = |name: &str| {
        let msg = format!(
            "An 'in' doesn't take a call of '{name}' for its right side, as '{name}' returns an \
             element of an array, even one that is an array: put it in an 'array' variable first"
        );
        (msg, DeclSource::User)
    };

    assert_eq!(said("if (i in f()) {}"), [msg("f")]);
    // However it is called.
    assert_eq!(said("if (i in Call(f)) {} if (i not in (rf.Call(f))) {}"), [msg("f"), msg("f")]);
    // And so is a function that returns what a call of it does.
    assert_eq!(said("fn g() { return f(); }; if (i in g()) {}"), [msg("g")]);

    // An element is a condition like any number, and a variable has it
    // for what the variable is.
    assert_eq!(said("while (f()) {} array a = f(); if (i in a) {}"), []);
    // What the two builds make something else of is not known.
    assert_eq!(said("if (i in f()[0]) {}"), []);
}

#[test]
fn a_function_is_called_for_anything_while_it_is_declared() {
    // The compiler is through with a function before it knows what the
    // function returns.
    let in_f = |stmts: &str| {
        let function = format!("ref f = fn (int n) {{ {stmts} return \"a\"; }};");
        let statement = format!("fn f(int n) {{ {stmts} return \"a\"; }};");
        // After it, the function is called for what it returns.
        let after = |x: &str| compared(&format!("{x} while (f(1)) {{}}"));
        assert_eq!(after(&function), [STRING], "{stmts}");
        assert_eq!(after(&statement), [STRING], "{stmts}");
    };
    in_f("while (f(n - 1)) {}");
    in_f("i = f(n) ? 1 : 2; while (n && f(n)) {} for (; Call(f, n);) {}");
    in_f("if (n) { return \"b\"; } while (f(0)) {}");
    // In a function in it, too, and in what that one returns.
    in_f("ref g = fn () { while (f(1)) {} return 1; };");
    in_f("ref g = fn () { return f(1); }; while (g()) {}");

    let stmts = "array t; int i; ref f = fn () { if (i in f()[0]) {} return [[1]]; };";
    assert_eq!(errors(stmts), []);
    assert_eq!(errors(&format!("{stmts} if (i in f()[0]) {{}}")).len(), 1);

    // A function that returns what a call of itself does returns
    // anything, and so does one that calls a function declared after it.
    assert_eq!(compared("fn f() { return f(); }; while (f()) {}"), []);
    let stmts = "fn f() { return g(); }; fn g() { return f(); }; while (f()) {} while (g()) {}";
    assert_eq!(compared(stmts), []);
    let stmts = "ref f = fn () { ref g = fn () { return f(); }; return g(); }; while (f()) {}";
    assert_eq!(compared(stmts), []);
}
