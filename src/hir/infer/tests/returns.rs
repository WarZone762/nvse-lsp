//! What the `return`s of a function have, next to the first one of them.

use super::*;

/// The `return`s among the statements of a function that have something
/// else than the first one of their function does, in the order of the
/// text: each as what it has after what the first one has, and with what
/// that rests on. They are all that is wrong with the statements.
fn returned(stmts: &str) -> Vec<(String, DeclSource)> {
    let decls = "array t; string s; ref rf; int c; double d;";
    let said = errors(&format!("{decls} {stmts}")).into_iter().map(|(msg, source)| {
        let rest = msg.strip_prefix("A 'return' can't have ");
        let rest = rest.unwrap_or_else(|| panic!("{msg}"));
        let (later, rest) = rest.split_once(" where the first one of the function has ").unwrap();
        let (first, rest) = rest.split_once(": xNVSE's compiler takes the first for").unwrap();
        assert!(rest.starts_with(" what the function returns"), "{msg}");
        (format!("{later} after {first}"), source)
    });
    said.collect()
}

/// [`returned`] of two values, the first of which is the one of the
/// first `return`, where the script alone says what they are.
fn returned_after(first: &str, later: &str) -> Vec<String> {
    let said = returned(&format!("if (c) {{ return {first}; }} return {later};"));
    said.into_iter().inspect(|x| assert_eq!(x.1, DeclSource::User)).map(|x| x.0).collect()
}

const NONE: [&str; 0] = [];

#[test]
fn a_function_returns_what_its_first_return_has() {
    assert_eq!(returned_after("1", "\"a\""), ["a string after a number"]);
    assert_eq!(returned_after("\"a\"", "1"), ["a number after a string"]);
    assert_eq!(returned_after("1", "[1]"), ["an array after a number"]);
    assert_eq!(returned_after("t", "s"), ["a string after an array"]);
    assert_eq!(returned_after("1", "GetSelf()"), ["a form after a number"]);
    assert_eq!(returned_after("GetSelf()", "0"), ["a number after a form"]);
    assert_eq!(returned_after("1", "fn () -> 1"), ["a function after a number"]);
    assert_eq!(returned_after("1::2", "1"), ["a number after a pair"]);

    // A variable is a value of its type, and so is what is made of one.
    assert_eq!(returned_after("c", "1.5"), NONE);
    assert_eq!(returned_after("d", "c + 1"), NONE);
    assert_eq!(returned_after("s", "\"a\" + s"), NONE);
    assert_eq!(returned_after("\"a${c}\"", "$c"), NONE);
    assert_eq!(returned_after("t", "[1]"), NONE);
    assert_eq!(returned_after("{\"a\"::1}", "t[0:1]"), NONE);
    assert_eq!(returned_after("null", "-c"), NONE);
    assert_eq!(returned_after("c", "(s)"), ["a string after a number"]);
    assert_eq!(returned_after("c", "c ? s : 1"), ["a string after a number"]);
    assert_eq!(returned_after("c", "s = \"a\""), ["a string after a number"]);
    assert_eq!(returned_after("s", "c -= 1"), ["a number after a string"]);
}

#[test]
fn a_number_and_a_boolean_return_as_each_other() {
    assert_eq!(returned_after("1", "c == 2"), NONE);
    assert_eq!(returned_after("true", "c"), NONE);
    assert_eq!(returned_after("!c", "c in t"), NONE);
    // Anything is true or false, and nothing else is what a boolean is.
    assert_eq!(returned_after("c == 1", "s"), NONE);
    assert_eq!(returned_after("true", "t"), NONE);
    assert_eq!(returned_after("false", "GetSelf()"), NONE);
    assert_eq!(returned_after("s", "c == 1"), ["a boolean after a string"]);
    assert_eq!(returned_after("GetSelf()", "true"), ["a boolean after a form"]);
}

#[test]
fn a_ref_variable_returns_as_a_form_and_no_form_as_one() {
    assert_eq!(returned_after("GetSelf()", "rf"), NONE);
    assert_eq!(returned_after("rf", "rf"), NONE);
    assert_eq!(returned_after("rf", "GetSelf()"), ["a form after a 'ref' variable"]);
    assert_eq!(returned_after("rf", "0"), ["a number after a 'ref' variable"]);
    assert_eq!(returned_after("1", "rf"), ["a 'ref' variable after a number"]);
    // An assignment is a form.
    assert_eq!(returned_after("GetSelf()", "rf = GetSelf()"), NONE);
    // A function is a form, too.
    assert_eq!(returned_after("GetSelf()", "fn () -> 1"), NONE);
    assert_eq!(returned_after("rf", "fn () -> 1"), ["a function after a 'ref' variable"]);

    // The player is a form in every load order.
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", false);
    db.add_form(source, "player".into(), Ty::form(FormType::ACHR));
    let text = in_fn("int c; if (c) { return 1; } return player;");
    let said = published(&mut db, &text);
    assert_eq!(said.len(), 1, "{said:?}");
    assert_eq!(said[0].0, DiagnosticSeverity::Error);
    assert!(said[0].1.starts_with("A 'return' can't have a form where"), "{said:?}");
}

#[test]
fn what_is_anything_returns_with_nothing_else() {
    let anything = "what is anything to the compiler";
    assert_eq!(returned_after("1", "GetModLocalData(\"a\")"), [format!(
        "{anything} after a number"
    )]);
    assert_eq!(returned_after("ar_Find(1, t)", "1"), [format!("a number after {anything}")]);
    assert_eq!(returned_after("s", "q.x"), [format!("{anything} after a string")]);
    assert_eq!(returned_after("q.x", "GetModLocalData(\"a\")"), NONE);
    // A command that calls a function is called for anything, with what
    // is no function of the script.
    assert_eq!(returned_after("1", "Call(rf)"), [format!("{anything} after a number")]);
    assert_eq!(returned_after("1", "call(fn () -> 1)"), [format!("{anything} after a number")]);
    assert_eq!(returned_after("rf()", "Call(u, 1)"), NONE);

    // A number and anything add up to a number, and are anything times
    // each other: a string times a number is a string.
    let call = "GetModLocalData(\"a\")";
    assert_eq!(returned_after("1", &format!("c + {call}")), NONE);
    assert_eq!(returned_after("1", &format!("{call} - c")), NONE);
    assert_eq!(returned_after("1", &format!("c * {call}")), [format!("{anything} after a number")]);
    assert_eq!(returned_after("1", &format!("{call} * 2")), [format!("{anything} after a number")]);
    assert_eq!(returned_after("1", &format!("{call} + {call}")), [format!(
        "{anything} after a number"
    )]);
    assert_eq!(returned_after("s", &format!("s * {call}")), NONE);
    // A variable has the type that it is declared with.
    assert_eq!(returned_after("1", &format!("c = {call}")), NONE);
}

#[test]
fn a_function_that_calls_itself_returns_anything() {
    let anything = "what is anything to the compiler after a number".to_string();
    let user = |x: &String| (x.clone(), DeclSource::User);
    let in_f = |stmts: &str| {
        let function = returned(&format!("ref f = fn (int n) {{ {stmts} }};"));
        assert_eq!(function, returned(&format!("fn f(int n) {{ {stmts} }};")), "{stmts}");
        function
    };
    assert_eq!(in_f("if (n < 2) { return 1; } return n * f(n - 1);"), [user(&anything)]);
    assert_eq!(in_f("if (n < 2) { return 1; } return f(n - 1) + f(n - 2);"), [user(&anything)]);
    assert_eq!(in_f("if (n < 2) { return 1; } return Call(f, n - 1);"), [user(&anything)]);
    let first = "a number after what is anything to the compiler".to_string();
    assert_eq!(in_f("if (n < 2) { return f(n - 1); } return 1;"), [user(&first)]);

    // A number and anything add up to a number.
    assert_eq!(in_f("if (n < 2) { return 1; } return n + f(n - 1);"), []);
    assert_eq!(in_f("if (n < 2) { return 1; } return f(n - 1) - 1;"), []);
    // And a variable has its type.
    assert_eq!(in_f("if (n < 2) { return 1; } int m = f(n - 1); return n * m;"), []);
    // What is anything is returned with anything.
    assert_eq!(in_f("if (n < 2) { return f(0); } return n * f(n - 1);"), []);
    assert_eq!(in_f("return n * f(n - 1);"), []);

    // A script is called for anything, and is one that calls itself.
    let anything = "A 'return' can't have what is anything to the compiler where";
    let text = "name fact; fn (int n) { if (n < 2) { return 1; } return n * fact(n - 1); }";
    let said = diagnostics(text);
    assert_eq!(said.len(), 1, "{said:?}");
    assert!(said[0].0.starts_with(anything), "{said:?}");
}

#[test]
fn a_call_returns_what_its_function_returns_first() {
    let user = |x: &str| (x.to_string(), DeclSource::User);
    let after = |first: &str, later: &str| {
        let decls = "ref f = fn () { return 1; }; ref g = fn () { return s; }; ref h = fn () { c \
                     = 1; }; ref k = fn () { return rf; };";
        returned(&format!("{decls} if (c) {{ return {first}; }} return {later};"))
    };
    assert_eq!(after("1", "f()"), []);
    assert_eq!(after("1", "g()"), [user("a string after a number")]);
    assert_eq!(after("f()", "Call(g)"), [user("a string after a number")]);
    // A command calls the same function on a reference.
    assert_eq!(after("1", "rf.Call(f)"), []);
    assert_eq!(after("rf.Call(f)", "rf.CallAfterSeconds(1, f)"), []);
    assert_eq!(after("1", "rf.Call(g)"), [user("a string after a number")]);
    assert_eq!(after("1", "rf.Call(rf)"), [user(
        "what is anything to the compiler after a number"
    )]);
    assert_eq!(after("g()", "\"a\""), []);
    // A `ref` variable is one where the function returns it.
    assert_eq!(after("k()", "GetSelf()"), [user("a form after a 'ref' variable")]);
    assert_eq!(after("GetSelf()", "k()"), []);
    // A call without a value is no first value, and no other one.
    assert_eq!(after("h()", "1"), []);
    assert_eq!(after("h()", "h()"), []);
    assert_eq!(after("1", "h()"), [user("a call without a value after a number")]);

    // A plugin says what its commands return.
    let plugin = [("a string after a number".to_string(), DeclSource::Bundled)];
    assert_eq!(returned("if (c) { return 1; } return GetTimeStamp();"), plugin);
    assert_eq!(returned("if (c) { return GetTimeStamp(); } return c;"), [(
        "a number after a string".to_string(),
        DeclSource::Bundled
    )]);
    assert_eq!(returned("if (c) { return s; } return GetTimeStamp();"), []);
}

#[test]
fn a_script_returns_anything_where_no_command_has_its_name() {
    let said = |name: &str| {
        let mut db = Database::new();
        db.load_functions();
        add_doc(&mut db, "lib", &format!("name {name}; fn (int n) {{ return n; }}"));
        published(&mut db, &in_fn(&format!("if (c) {{ return 1; }} return {name}(1);")))
    };
    let lib = said("Lib");
    assert_eq!(lib.len(), 1, "{lib:?}");
    assert!(lib[0].1.starts_with("A 'return' can't have what is anything to"), "{lib:?}");
    // The command is what is called where the script is not loaded.
    assert_eq!(said("GetSecondsPassed"), []);
}

#[test]
fn every_function_has_its_first_return() {
    let user = |x: &str| (x.to_string(), DeclSource::User);
    assert_eq!(returned("ref g = fn () { return \"a\"; }; return 1;"), []);
    assert_eq!(returned("fn g() { return \"a\"; }; if (c) { return 1; } return 2;"), []);
    let stmts = "if (c) { return 1; } ref g = fn () { if (c) { return \"a\"; } return [1]; }; \
                 Call(fn () { if (c) { return t; } return 2; }); return \"b\";";
    assert_eq!(returned(stmts), [
        user("an array after a string"),
        user("a number after an array"),
        user("a string after a number"),
    ]);

    // In the order of the text, wherever a `return` is.
    let stmts = "while (c) { if (c) { return 1; } else { return s; } } for ([int v] in t) { \
                 return v; } match (c) { 1 -> { return t; } _ -> { return 2; } } return d;";
    assert_eq!(returned(stmts), [user("a string after a number"), user("an array after a number")]);
    // A `return` without a value is no first one, and goes with any.
    assert_eq!(returned("if (c) { return; } if (c) { return 1; } return;"), []);
    assert_eq!(returned("if (c) { return; } if (c) { return 1; } return s;"), [user(
        "a string after a number"
    )]);
}

#[test]
fn a_return_that_is_not_known_proves_nothing() {
    let user = |x: &str| (x.to_string(), DeclSource::User);
    // The first one might be what is not known, and then nothing is
    // known of the ones after it.
    assert_eq!(returned("if (c) { return u; } if (c) { return 1; } return s;"), []);
    assert_eq!(returned("if (c) { return Foo(); } if (c) { return 1; } return s;"), []);
    assert_eq!(returned("if (c) { return 1; } if (c) { return u; } return s;"), [user(
        "a string after a number"
    )]);
    assert_eq!(returned("if (c) { return 1; } return c++;"), []);
}

#[test]
fn an_element_returns_as_what_is_in_it() {
    assert_eq!(returned_after("1", "t[0]"), NONE);
    assert_eq!(returned_after("s", "*t"), NONE);
    assert_eq!(returned_after("t[0]", "t[1]"), NONE);
    assert_eq!(returned_after("t[0]", "1"), ["a number after an element of an array"]);
    assert_eq!(returned_after("t[0]", "GetModLocalData(\"a\")"), ["what is anything to the \
                                                                   compiler after an element of \
                                                                   an array"]);
    // It is anything to the compiler of the editor, and what the two
    // builds make something else of is not known.
    assert_eq!(returned_after("GetModLocalData(\"a\")", "t[0]"), NONE);
    assert_eq!(returned_after("1", "t[0][1]"), NONE);
    assert_eq!(returned_after("s", "t[0] + t[1]"), NONE);
    assert_eq!(returned_after("s", "t[0] + 1"), ["a number after a string"]);

    // A call is an element where its function returns one.
    let user = |x: &str| (x.to_string(), DeclSource::User);
    let f = "ref f = fn () { return t[0]; };";
    assert_eq!(returned(&format!("{f} if (c) {{ return f(); }} return 1;")), [user(
        "a number after an element of an array"
    )]);
    assert_eq!(returned(&format!("{f} if (c) {{ return 1; }} return f();")), []);
    assert_eq!(returned(&format!("{f} if (c) {{ return f(); }} return t[1];")), []);

    // A part of a string variable is a string, and no string is one.
    assert_eq!(returned_after("\"a\"", "s[0]"), NONE);
    assert_eq!(returned_after("s[0]", "s[1:2]"), NONE);
    assert_eq!(returned_after("s[0]", "\"a\""), ["a string after a part of a string variable"]);
    assert_eq!(returned_after("1", "s[0]"), ["a part of a string variable after a number"]);
    assert_eq!(returned_after("TypeOf(c)[0]", "\"a\""), NONE);
}

#[test]
fn a_variable_gives_a_returned_value_its_type() {
    let hint = |stmts: &str| {
        let said = errors(&format!("array t; ref rf; int c; {stmts}"));
        assert_eq!(said.len(), 1, "{said:?}");
        let (_, hint) = said[0].0.split_once("what the function returns").unwrap();
        hint.to_string()
    };
    let later = ". Put the value in a variable first, which has a type";
    let first = ". Put the value of the first one in a variable, which has a type";
    assert_eq!(hint("if (c) { return 1; } return c * GetModLocalData(\"a\");"), later);
    assert_eq!(hint("if (c) { return rf; } return GetSelf();"), later);
    assert_eq!(hint("if (c) { return GetModLocalData(\"a\"); } return 1;"), first);
    assert_eq!(hint("if (c) { return t[0]; } return 1;"), first);
    // No variable makes a number of a string.
    assert_eq!(hint("if (c) { return 1; } return \"a\";"), "");
    assert_eq!(hint("if (c) { return GetSelf(); } return 0;"), "");
}

#[test]
fn an_operator_returns_what_it_makes() {
    for op in ["-", "/", "%", "^", "|", "&", "<<", ">>"] {
        assert_eq!(returned_after("s", &format!("c {op} 2")), ["a number after a string"], "{op}");
        assert_eq!(returned_after("1", &format!("c {op} 2")), NONE, "{op}");
    }
    for op in ["-", "~", "#"] {
        assert_eq!(returned_after("s", &format!("{op}c")), ["a number after a string"], "{op}");
    }
    assert_eq!(returned_after("s", "!c"), ["a boolean after a string"]);
    assert_eq!(returned_after("1", "$c"), ["a string after a number"]);
    assert_eq!(returned_after("1", "&t"), ["an array after a number"]);

    // An assignment is the variable that it is to.
    assert_eq!(returned_after("1", "rf = GetSelf()"), ["a form after a number"]);
    assert_eq!(returned_after("1", "t = [1]"), ["an array after a number"]);
    assert_eq!(returned_after("1", "s += \"a\""), ["a string after a number"]);
    assert_eq!(returned_after("s", "c += 1"), ["a number after a string"]);
}

#[test]
fn a_subscript_returns_by_what_is_subscripted() {
    let element = "an element of an array";
    // Whatever the key is, where nothing says what it is. An element is
    // what nothing else is, and is itself a value of any type.
    assert_eq!(returned_after("t[u]", "1"), [format!("a number after {element}")]);
    assert_eq!(returned_after("[1, 2][u]", "s"), [format!("a string after {element}")]);
    assert_eq!(returned_after("t[0]", "1"), [format!("a number after {element}")]);
    assert_eq!(returned_after("1::2", "t[u]"), [format!("{element} after a pair")]);
    assert_eq!(returned_after("1", "t[u]"), NONE);
    // A string that is no variable has strings for characters.
    assert_eq!(returned_after("1", "\"abc\"[u]"), ["a string after a number"]);
    assert_eq!(returned_after("\"a\"", "\"abc\"[u]"), NONE);
    // Nothing is known of a name that nothing declares.
    assert_eq!(returned_after("1", "u[0]"), NONE);
    assert_eq!(returned_after("u[0]", "1"), NONE);
}

#[test]
fn a_command_that_calls_returns_what_it_calls() {
    let anything = ["what is anything to the compiler after a number"];
    // A name that nothing declares is no function of the script.
    assert_eq!(returned_after("1", "Call(u, 1)"), anything);
    for command in ["CallAfterSeconds", "CallAfterFrames", "CallForSeconds"] {
        assert_eq!(returned_after("1", &format!("{command}(1, rf)")), anything);
        assert_eq!(returned_after("1", &format!("{command}(1, u)")), anything);
        let stmts = format!(
            "ref g = fn () {{ return s; }}; if (c) {{ return 1; }} return {command}(1, g);"
        );
        assert_eq!(returned(&stmts), [("a string after a number".into(), DeclSource::User)]);
    }
}
