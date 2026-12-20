//! What a name is the name of where it is used: a variable, a command, a form
//! or a member of one.

use super::*;

const NO_MEMBERS: &str = "Member access not valid here: the left side of '.' must be the name of \
                          a form or of a persistent reference";

#[test]
fn only_the_name_of_a_form_has_members() {
    let msg = |x: &str| (format!("{NO_MEMBERS}{x}"), DeclSource::User);
    assert_eq!(errors("ref rf; int i = rf.x;"), [msg(", and 'rf' is a variable")]);
    assert_eq!(errors("int i = GetSelf().x;"), [msg("")]);
    assert_eq!(errors("int i = (q).x; q.a.b = 1;"), [msg(""), msg("")]);
    // A variable of the script and a parameter are variables.
    let variable = [msg(", and 'rf' is a variable")];
    assert_eq!(diagnostics("name a; ref rf; GameMode { int i = rf.x; }"), variable);
    assert_eq!(diagnostics("name a; fn (ref rf) { int i = rf.x; }"), variable);
    assert_eq!(errors("ref f = fn (ref rf) -> rf.x;"), variable);
    // And what is no form is not said twice.
    assert_eq!(errors("int n; int i = n.x;"), [msg(", and 'n' is a variable")]);

    // A name that nothing declares is the name of a form.
    assert_eq!(errors("int i = q.x; q.x = 1; \"${q.x}\";"), []);
    // A call is on a reference, whatever holds it.
    assert_eq!(errors("ref rf; rf.Kill(); GetSelf().Kill(); (rf).Kill();"), []);
}

#[test]
fn a_command_after_a_dot_is_called() {
    let msg = |x: &str| {
        format!("'{x}' is a command from Base game, and a call takes parentheses: '{x}()'")
    };
    let said = warnings(&in_fn("int i = q.IsInCombat; q.Kill;"));
    assert_eq!(said, [msg("IsInCombat"), msg("Kill")]);
    // By its alias, too, and in any case.
    assert_eq!(warnings(&in_fn("int i = q.GetAV + q.getav;")), [msg("GetAV"), msg("getav")]);
    // And from wherever every load order has it.
    let xnvse = "'TypeOf' is a command from NVSE, and a call takes parentheses: 'TypeOf()'";
    assert_eq!(warnings(&in_fn("int i = q.TypeOf;")), [xnvse]);

    // A variable has no members, so that it can't be anything else.
    let error = [(msg("IsInCombat"), DeclSource::User)];
    assert_eq!(errors("ref rf; int i = rf.IsInCombat;"), error);
    assert_eq!(errors("int i = GetSelf().IsInCombat;"), error);

    // A script might have a variable with the name of a command of a
    // plugin that its author doesn't have.
    assert_eq!(warnings(&in_fn("int i = q.GetArrayValue; int j = q.NoCommand;")), [""; 0]);
    assert_eq!(
        errors("ref rf; int i = rf.GetArrayValue;")[0].0,
        format!("{NO_MEMBERS}, and 'rf' is a variable")
    );
}

#[test]
fn a_command_that_is_not_called_is_no_value() {
    let base = |x: &str| no_value(x, "Base game");
    // NVSE's compiler can't resolve the name, wherever a value is.
    let said = warnings(&in_fn("ref rf = GetSelf; if (IsInCombat) {} x = [getav]; GetSelf;"));
    assert_eq!(said, [base("GetSelf"), base("IsInCombat"), base("getav"), base("GetSelf")]);
    let said = warnings(&in_fn("string s = \"${GetSelf}\"; GetSelf = 1; return GetSelf;"));
    assert_eq!(said, [base("GetSelf"), base("GetSelf"), base("GetSelf")]);
    // Whether the plugin of the command is loaded or not.
    let said = warnings(&in_fn("ref rf = GetArrayValue; x = TypeOf;"));
    assert_eq!(said, [no_value("GetArrayValue", "JIP LN NVSE"), no_value("TypeOf", "NVSE")]);
    // A loop that is gone over more than once says it once.
    assert_eq!(warnings(&in_fn("while (c) { while (c) { x = GetSelf; } }")), [base("GetSelf")]);
    // What the name is then is not known, and nothing else is said of it.
    let said = warnings(&in_fn("int i = GetSelf; x = GetSelf + 1; GetSelf.Kill();"));
    assert_eq!(said, [base("GetSelf"), base("GetSelf"), base("GetSelf")]);

    // A name that is called is the command, and one that nothing is known
    // of might be the name of a form.
    assert_eq!(warnings(&in_fn("ref rf = GetSelf(); x = NoCommand;")), [""; 0]);
}

#[test]
fn an_argument_might_be_a_name_that_a_command_has_for_a_value() {
    // An actor value, and a critical stage that JIP has a command with
    // the name of.
    let stmts = "ref rf; rf.GetAV(Health); rf.SetCriticalStage(None); ar_List(None, GetSelf);";
    assert_eq!(warnings(&in_fn(stmts)), [""; 0]);
    // A command that isn't known here might take one too.
    assert_eq!(warnings(&in_fn("ref rf; NoCommand(None); rf.NoCommand(None);")), [""; 0]);
    // A parameter that takes no such name has the command for what it is.
    let said = warnings(&in_fn("Player.MoveTo(GetSelf);"));
    assert_eq!(said, ["Cannot convert from fn() -> ref? to Reference"]);
    // And the name is none of the kind inside of anything else.
    let said = warnings(&in_fn("ref rf; rf.GetAV((None)); ar_List([None], \"a\"::None);"));
    assert_eq!(said, [(); 3].map(|()| no_value("None", "JIP LN NVSE")));

    // What a variable or a script is called with is a value.
    let said = warnings(&in_fn("ref f = fn (ref g) { return 1; }; f(GetSelf);"));
    assert_eq!(said, [no_value("GetSelf", "Base game")]);
    let mut db = Database::new();
    db.load_functions();
    add_doc(&mut db, "lib", "name lib; fn (ref rf) {}");
    let said = published(&mut db, &in_fn("lib(GetSelf);"));
    assert_eq!(said, [(Severity::Warning, no_value("GetSelf", "Base game"))]);
}

#[test]
fn a_form_with_the_name_of_a_command_is_a_value() {
    let mut db = Database::new();
    db.load_json();
    // A script is a form.
    add_doc(&mut db, "lib", "name GetSelf; fn () {}");

    // An idle of the game, one of a plugin by another name of a command,
    // and the script.
    let said = published(&mut db, &in_fn("ref a = StartCannibal; ref b = Flee; ref c = GetSelf;"));
    assert_eq!(said, []);
    let said = published(&mut db, &in_fn("ref rf = IsInCombat;"));
    assert_eq!(said, [(Severity::Warning, no_value("IsInCombat", "Base game"))]);
}

#[test]
fn a_variable_has_no_name_of_a_command() {
    let msg = |x: &str, from: &str| {
        let conflict = "conflicts with a command with the same name";
        (format!("Variable name '{x}' {conflict}, from {from}"), DeclSource::User)
    };
    assert_eq!(errors("int MenuMode = 1;"), [msg("MenuMode", "Base game")]);
    let both = errors("int menumode; ref Floor;");
    assert_eq!(both, [msg("menumode", "Base game"), msg("Floor", "NVSE")]);
    // An override of a command is the command, from where it was.
    assert_eq!(errors("string TypeOf;"), [msg("TypeOf", "NVSE")]);

    let alias = |x: &str, from: &str, of: &str| {
        (format!("{}: it is another name of '{of}'", msg(x, from).0), DeclSource::User)
    };
    let both = errors("ref r; int GetAV;");
    assert_eq!(both, [alias("r", "NVSE", "Rand"), alias("GetAV", "Base game", "GetActorValue")]);

    assert_eq!(errors("int MenuModes; int GetSelf2; int rf;"), []);
    // A name that a plugin had for a command that does nothing, and has
    // no more.
    assert_eq!(errors("int EmptyCommand;"), []);
}

#[test]
fn whatever_declares_a_variable_declares_its_name() {
    let conflicts = |text: &str| {
        let names = diagnostics(text).into_iter().map(|x| {
            assert!(x.0.contains(" conflicts with a command with the same name"), "{}", x.0);
            x.0.split('\'').nth(1).unwrap().to_string()
        });
        names.collect::<Vec<_>>().join(" ")
    };

    assert_eq!(conflicts("name a; int GetSelf; GameMode { ref Enable; }"), "GetSelf Enable");
    assert_eq!(conflicts("name a; fn (int GetSelf, ref Enable) {}"), "GetSelf Enable");
    assert_eq!(conflicts(&in_fn("ref f = fn (int GetSelf) -> 1;")), "GetSelf");
    assert_eq!(conflicts(&in_fn("for (int GetSelf = 0; c;) {}")), "GetSelf");
    assert_eq!(conflicts(&in_fn("for ([int GetSelf, ref Enable] in t) {}")), "GetSelf Enable");
    assert_eq!(conflicts(&in_fn("for (array GetSelf in t) {}")), "GetSelf");
    // A function that a statement declares is a variable.
    assert_eq!(conflicts(&in_fn("fn GetSelf() {};")), "GetSelf");
    // A loop that is gone over more than once says it once.
    assert_eq!(conflicts(&in_fn("while (c) { while (c) { int GetSelf; } }")), "GetSelf");

    // The matched value of an arm has another name in what NVSE compiles.
    assert_eq!(conflicts(&in_fn("match (x) { GetSelf: GetSelf > 1 -> {} }")), "");
    // A script has the name that it has.
    assert_eq!(conflicts("name GetSelf; fn () {}"), "");
    // And still declares no variable with it.
    assert_eq!(conflicts("name GetSelf; fn () { int GetSelf; }"), "GetSelf");
}

#[test]
fn the_name_of_a_command_of_a_plugin_is_a_warning() {
    let msg = |x: &str, rest: &str| {
        format!(
            "Variable name '{x}' conflicts with a command with the same name, from JIP LN NVSE: \
             {rest}the script doesn't compile where that plugin is loaded"
        )
    };
    assert_eq!(warnings(&in_fn("int GetArrayValue;")), [msg("GetArrayValue", "")]);
    let alias = "it is another name of 'GetLeftStickX', and ";
    assert_eq!(warnings(&in_fn("int GetLSX;")), [msg("GetLSX", alias)]);
    // The command that JIP has for an opcode without one, which is one
    // that a variable is easily named like.
    assert_eq!(warnings(&in_fn("int none;")), [msg("none", "")]);
    // Where a value has a name of its own, it is no command.
    assert_eq!(warnings(&in_fn("ref rf; rf.SetCriticalStage(None); x = NONE();")), [""; 0]);
}

#[test]
fn the_parameter_of_a_block_is_no_variable_and_no_command() {
    let msg = |name: &str, what: &str| {
        format!(
            "'{name}' is {what}, and the parameter of a block is the name of a form: xNVSE's \
             compiler crashes when no form has the name"
        )
    };
    let variable = warnings("name a; ref myVar; OnActivate::myVar {}");
    assert_eq!(variable, [msg("myVar", "a variable of the script")]);
    let command = warnings("name a; OnActivate::GetSelf {} OnHit::flr {}");
    let commands = [("GetSelf", "Base game"), ("flr", "NVSE")];
    assert_eq!(command, commands.map(|x| msg(x.0, &format!("a command from {}", x.1))));

    // A name that nothing is known of might be the name of a form.
    assert_eq!(warnings("name a; OnActivate::Foo {} OnActivate {}"), [""; 0]);
    // A variable of a block is no variable of the script.
    assert_eq!(warnings("name a; OnActivate::Foo { ref Foo; }"), [""; 0]);
}

#[test]
fn the_parameter_of_a_block_is_a_form_that_has_its_name() {
    let mut db = Database::new();
    db.load_json();
    // A script is a form.
    add_doc(&mut db, "lib", "name lib; fn () {}");

    // Each of the names is one of a form, whatever else has it: the
    // player, a quest, an idle with the name of a command, and a script.
    for name in ["Player", "VNPCFollowers", "StartCannibal", "startcannibal", "lib"] {
        let text = format!("name a; ref {name}; OnActivate::{name} {{}}");
        let said = published(&mut db, &text);
        assert!(!said.iter().any(|x| x.1.contains("the parameter of a block")), "{said:?}");
    }
    let said = published(&mut db, "name a; OnActivate::GetSelf {}");
    assert_eq!(said.len(), 1, "{said:?}");
}

#[test]
fn a_hex_number_has_its_prefix_in_lower_case() {
    let msg = "'0X1F' is a name, and no number: a hex number starts with '0x', in lower case";
    assert_eq!(warnings(&in_fn("int i = 0X1F;")), [msg]);
    assert_eq!(warnings(&in_fn("while (c) { while (c) { i = 0X1F; } }")), [msg]);
    // An argument of a command is no number either.
    assert_eq!(warnings(&in_fn("ar_List(0X1F);")), [msg]);
    // A number, and a name that is no number in either case.
    assert_eq!(warnings(&in_fn("int i = 0x1F + 0X1G + 0X;")), [""; 0]);
}

#[test]
fn a_command_is_called_on_a_reference_whatever_else_has_its_name() {
    let mut db = Database::new();
    db.load_functions();
    add_doc(&mut db, "lib", "name IsActor; fn (string s) {}");

    // The guard is the command's, and the script is what the name is
    // called as without a reference.
    let text = in_fn("ref x; if (x.IsActor()) { probe(x); } if (IsActor(x)) { probe(x); }");
    let probes = probes_db(&mut db, &text);
    assert_eq!(probes[0].0, Ty::forms(form_sets::ACTOR));
    assert_eq!(probes[1].0, Ty::ref_().or_nothing());

    let file_id = add_doc(&mut db, "calls", &in_fn("ref x; x.IsActor(1, 2); IsActor(x);"));
    for _ in db.analyze_workspace() {}
    let said = db[file_id].type_diagnostics.iter().map(|x| x.msg.as_str()).collect_vec();
    assert_eq!(said, ["Cannot convert from ref to string"]);
}

#[test]
fn a_form_is_named_by_a_name_that_a_command_has() {
    let mut db = Database::new();
    db.load_json();
    // An idle of a plugin, which proves nothing, and the command that
    // starts it.
    let text = in_fn("probe(StartCannibal); probe(StartCannibal());");
    let probes = probes_db(&mut db, &text);
    assert_eq!(probes[0].0, Ty::Any);
    assert!(!probes[1].0.is_any());
}

#[test]
fn a_script_is_not_called_on_a_reference() {
    let script = |call: &str| format!("name lib; fn (int x) {{ ref rf; {call} }}");
    assert_eq!(diagnostics(&script("lib(\"s\");")).len(), 1);
    // Only a command is, so the parameters of the script say nothing of
    // the call.
    assert_eq!(diagnostics(&script("rf.lib(\"s\");")), []);
}

#[test]
fn nothing_is_assigned_to_a_script() {
    let msg = |name: &str, whose: &str| {
        format!(
            "'{name}' is the name of {whose}, and nothing is assigned to a script: this compiles \
             only where a global variable has the name"
        )
    };
    let own = msg("a", "this script");

    // Whatever is assigned, and however.
    for stmts in [
        "a = 1;",
        "a = \"s\";",
        "a = [1, 2];",
        "ref v; a = v;",
        "a = fn () {};",
        "a += 1;",
        "a -= 1;",
        "a *= 2;",
        "a++;",
        "a--;",
        "ref f = fn () { a = 1; };",
        "while (x) { a = 1; }",
    ] {
        assert_eq!(said(stmts), [own.as_str()], "{stmts}");
    }
    assert_eq!(said_of("GameMode { a = 1; }"), [own.as_str()]);
    assert_eq!(said("A = 1;"), [msg("A", "this script")]);
    assert_eq!(covered("a = 1 + 2;"), ["a"]);
    assert_eq!(covered("a++;"), ["a"]);
    // What is assigned has its own errors, and the assignment has no value
    // to say more of.
    let bad_value = "Cannot convert from \"s\" to number";
    assert_eq!(said("a = 1 - \"s\";"), [own.as_str(), bad_value]);
    assert_eq!(said("string s = a = 1; int n = a++;"), [own.as_str(), own.as_str()]);

    // A variable of the name is what the name is.
    assert_eq!(said("int a; a = 1; a++;"), [""; 0]);
    assert_eq!(said_of("fn (int a) { a = 1; }"), [""; 0]);
    assert_eq!(said_of("int a; fn () { a = 1; }"), [""; 0]);
    // The script is a form like any other where it is read.
    assert_eq!(said("ref v = a; int same = a == v; a();"), [""; 0]);
    // A name that nothing declares might be a global variable.
    assert_eq!(said("other = 1; other++;"), [""; 0]);

    // Another script is one as well. Either might have no form where the
    // script is compiled, which leaves the name to a global variable: it is
    // a warning.
    let mut db = Database::new();
    add_doc(&mut db, "b", "name b; fn () {}");
    let other = (Severity::Warning, msg("b", "a script"));
    let said = published(&mut db, &in_fn("b = 1; b++; b(); ref v = b;"));
    assert_eq!(said, [other.clone(), other]);
    let said = published(&mut db, &in_fn("a = 1; a -= 1; a++;"));
    assert_eq!(said, [(); 3].map(|()| (Severity::Warning, own.clone())));

    // A form of the name might be a global variable, which the name is then.
    let mut db = Database::new();
    let source = db.add_source("test", true);
    db.add_form(source, "a".into(), Ty::form(FormType::GLOB));
    db.add_form(source, "B".into(), Ty::form(FormType::GLOB));
    add_doc(&mut db, "b", "name b; fn () {}");
    assert_eq!(published(&mut db, &in_fn("a = 1; a++; b = 1; b++;")), []);
}
