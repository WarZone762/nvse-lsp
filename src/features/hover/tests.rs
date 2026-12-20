use tower_lsp_server::gen_lsp_types::{Contents, MarkupKind};

use super::code_block;
use crate::{
    db::Database,
    game_data::FormType,
    hir::ty::Ty,
    test_support::{open_files, workspace},
};

fn hover_files(files: &[&str]) -> String {
    let mut db = Database::new();
    hover_db(&mut db, files)
}

/// The text of the hover at the marker of the files of a workspace,
/// which take the place of the ones that the database has.
fn hover_db(db: &mut Database, files: &[&str]) -> String {
    let (file_id, pos) = open_files(db, files);
    let hover = db.doc(file_id).hover(pos).expect("no hover");
    let Contents::MarkupContent(content) = hover.contents else {
        panic!("unexpected hover {:?}", hover.contents)
    };
    assert_eq!(content.kind, MarkupKind::Markdown);

    // The text is all there is in the block of code.
    let text = content.value.strip_prefix("```nvsescript\n").and_then(|x| x.strip_suffix("\n```"));
    text.unwrap_or_else(|| panic!("not a block of code: {:?}", content.value)).into()
}

fn hover(text: &str) -> String {
    hover_files(&[text])
}

#[test]
fn a_hover_is_a_block_of_code() {
    assert_eq!(code_block("array<number> x"), "```nvsescript\narray<number> x\n```");
    assert_eq!(code_block("ref r\n.x number"), "```nvsescript\nref r\n.x number\n```");
    // The backticks of a text don't end the block.
    assert_eq!(code_block("\"a```b`\" s"), "````nvsescript\n\"a```b`\" s\n````");

    let (db, file_id, pos) = workspace(&["name a; fn () { array §xs = [1]; }"]);
    let hover = db.doc(file_id).hover(pos).expect("no hover");
    let Contents::MarkupContent(content) = hover.contents else { panic!("{hover:?}") };
    assert_eq!(content.kind, MarkupKind::Markdown);
    assert_eq!(content.value, "```nvsescript\narray<number> xs // inferred\n```");
}

#[test]
fn the_name_of_a_match_arm_is_the_matched_value() {
    let arm = |arm: &str| hover(&format!("name a; fn () {{ string s; match (s) {{ {arm} }} }}"));
    assert_eq!(arm("§n: n == \"b\" -> {}"), "string n // inferred");
    assert_eq!(arm("n: §n == \"b\" -> {}"), "string? n");
    assert_eq!(arm("n: n == \"b\" -> { §n; }"), "string? n");
    // An arm without a name doesn't declare one.
    assert_eq!(arm("§n -> {}"), "any n");
}

#[test]
fn what_is_in_a_map_is_hovered_like_anything_else() {
    let map =
        |pair: &str| hover(&format!("name a; fn () {{ string s; int n; array m = {{{pair}}}; }}"));
    assert_eq!(map("§s :: n"), "string? s");
    assert_eq!(map("s :: §n"), "number n");
    assert_eq!(map("\"k\" :: fn (int a) -> §a"), "number a");
}

#[test]
fn bool_is_another_name_for_int() {
    assert_eq!(hover("name a; fn () { bool §b = 1; }"), "number b");
}

#[test]
fn numbers_are_read_like_nvse_reads_them() {
    let value = |number: &str| hover(&format!("name a; fn () {{ int x = {number}; §x; }}"));
    assert_eq!(value("0xFF"), "255 x");
    assert_eq!(value("0b101"), "5 x");
    assert_eq!(value("0b1a"), "1 x");
    assert_eq!(value("1e5"), "100000 x");
    assert_eq!(value("2ab"), "2 x");
    assert_eq!(value("1.5"), "1.5 x");
}

#[test]
fn null_is_no_form_to_a_ref_and_the_number_0_to_anything_else() {
    // A variable that is stored it holds nothing, and is no number for it.
    assert_eq!(hover("name a; fn () { ref §r = null; }"), "ref? r");
    assert_eq!(hover("name a; fn () { ref §r = 0; }"), "ref? r");
    assert_eq!(hover("name a; fn () { ref r = null; §r; }"), "none r");
    assert_eq!(hover("name a; fn () { int §x = null; }"), "number x");
    assert_eq!(hover("name a; fn () { §g = null; }"), "number g // inferred");
    // An operator that assigns stores what it makes, which is a number.
    assert_eq!(hover("name a; fn () { §g -= null; }"), "number g // inferred");
}

/// The hover of a script that knows the commands and the player.
fn hover_game(text: &str) -> String {
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", false);
    db.add_form(source, "Player".into(), Ty::form(FormType::ACHR));
    hover_db(&mut db, &[text])
}

#[test]
fn a_variable_that_might_hold_nothing_says_so() {
    let var = |stmts: &str| hover_game(&format!("name a; fn () {{ {stmts} }}"));
    // One that is declared without a value holds nothing until it is stored
    // one.
    assert_eq!(var("ref §r;"), "ref? r");
    assert_eq!(var("string §s;"), "string? s");
    assert_eq!(var("array §t;"), "array? t");
    assert_eq!(var("ref §r; r = player;"), "ACHR? r // inferred");
    assert_eq!(var("string §s; s = \"a\";"), "string? s");
    assert_eq!(var("array §t; t = [1];"), "array<number>? t // inferred");
    // A number is never nothing: it is 0.
    assert_eq!(var("int §i;"), "number i");

    // One that is only stored something never does.
    assert_eq!(var("ref §r = player;"), "ACHR r // inferred");
    assert_eq!(var("string §s = \"a\";"), "string s");
    assert_eq!(var("array §t = [1];"), "array<number> t // inferred");
    // A string is all that is ever stored in a `string` variable, whatever
    // the value is, so that one with a value holds one from the start.
    assert_eq!(var("string s; string §t = s;"), "string t");
    assert_eq!(var("string s; string t = s; §t;"), "string t");
    // Unless it is stored nothing as well, or what might be.
    assert_eq!(var("ref §r = player; r = 0;"), "ACHR? r // inferred");
    assert_eq!(var("ref a; a = player; ref §b = a;"), "ACHR? b // inferred");
    assert_eq!(var("ref §r = GetSelf();"), "ref? r");
    assert_eq!(var("§g = GetSelf();"), "ref? g // inferred");
    assert_eq!(var("array §t = [GetSelf()];"), "array<ref?> t // inferred");
}

#[test]
fn a_number_in_a_ref_variable_is_the_id_of_a_form() {
    let var = |stmts: &str| hover_game(&format!("name a; fn () {{ {stmts} }}"));
    // It is no number of the variable, whatever it comes from.
    assert_eq!(var("ref §r = 5;"), "ref? r");
    assert_eq!(var("int i = 5; ref §r = i;"), "ref? r");
    assert_eq!(var("int i = 0; ref §r = i;"), "ref? r");
    assert_eq!(var("ref f = fn () -> 1; ref §r = f();"), "ref? r");
    assert_eq!(var("int i; ref §r = i;"), "ref? r");
    // And the form is no value of what the number comes from: a use of the
    // variable is none of that.
    assert_eq!(var("int §i = 5; ref r = i;"), "number i");
    assert_eq!(var("int §i; ref r = i; r.IsActor();"), "number i");
    // That goes for a number that only what flows into a value says of it.
    assert_eq!(var("g = 1; ref §r = g;"), "ref? r");
    assert_eq!(var("g = 1; ref §r = g; r.IsActor();"), "Reference? r // inferred");
    assert_eq!(var("§g = 1; ref r = g; r.IsActor();"), "number g // inferred");
    assert_eq!(var("array t = [1]; ref §r = t[0];"), "ref? r");
    assert_eq!(var("array §t = [1]; ref r = t[0]; r.IsActor();"), "array<number> t // inferred");
    assert_eq!(var("ref f = fn (x) { ref §r = x; }; f(1);"), "ref? r");
    // What holds no number is stored as it is, and used as the variable is.
    assert_eq!(var("g = player; ref §r = g;"), "ACHR r // inferred");
    assert_eq!(var("ref r = §g; r.IsActor();"), "Reference g // inferred");
    assert_eq!(var("ref r = §Foo(); r.IsActor();"), "fn Foo() -> Reference // inferred");
    assert_eq!(var("ref §a; ref b = a; b.IsActor();"), "Reference? a // inferred");
    assert_eq!(var("ref g = fn () -> 1; ref §f = g;"), "fn f() -> number // inferred");
    // The variable holds any form after it, or none, as the flow says.
    assert_eq!(var("ref §r = player; r = 5;"), "ref? r");
    assert_eq!(var("ref r = player; r = 5; §r;"), "ref? r");
    assert_eq!(var("int i; ref r = player; r = i + 1; §r;"), "ref? r");
    assert_eq!(var("ref §r = GetActorValue(\"Health\");"), "ref? r");
}

#[test]
fn a_variable_holds_what_the_flow_leaves_of_it() {
    let var = |stmts: &str| hover_game(&format!("name a; fn () {{ {stmts} }}"));
    assert_eq!(var("ref r = GetSelf(); §r;"), "ref? r");
    assert_eq!(var("ref r = GetSelf(); if (r) { §r; }"), "ref r");
    assert_eq!(var("ref r = GetSelf(); if (!r) { §r; }"), "none r");
    assert_eq!(var("ref r = GetSelf(); if (r == null) { return; } §r;"), "ref r");
    assert_eq!(var("ref r = player; r = 0; §r;"), "none r");
    assert_eq!(var("string s; if (c) { s = \"a\"; } §s;"), "string? s");
}

#[test]
fn a_use_says_the_kind_of_a_variable_and_not_that_it_holds_something() {
    let var = |stmts: &str| hover_game(&format!("name a; fn () {{ {stmts} }}"));
    // What is declared as what can be nothing stays so.
    assert_eq!(var("ref §r; r.IsActor();"), "Reference? r // inferred");
    assert_eq!(var("ref f = fn (ref §x) { x.IsActor(); };"), "Reference? x // inferred");
    assert_eq!(var("ref f = fn (ref §x) {};"), "ref? x");
    // And nothing says that of a name that nothing declares.
    assert_eq!(var("§g.IsActor();"), "Reference g // inferred");
}

#[test]
fn a_function_that_returns_no_value_is_no_variable_that_holds_nothing() {
    let var = |stmts: &str| hover_game(&format!("name a; fn () {{ {stmts} }}"));
    assert_eq!(var("ref §f = fn () {};"), "fn f() // inferred");
    assert_eq!(
        var("ref §f = fn () { if (c) { return 1; } };"),
        "fn f() -> number | void // inferred"
    );
    // A variable that might hold nothing is all that is known of what it
    // holds, which is not that the function returns no value.
    assert_eq!(var("string s; ref §f = fn () -> s;"), "fn f() -> any // inferred");
    assert_eq!(var("string s; q.§target = s;"), "any target");
    assert_eq!(
        var("ref r; ref §f = fn () { r = player; return r; };"),
        "fn f() -> ACHR? // inferred"
    );
}

#[test]
fn a_signature_says_nothing_of_nothing_for_its_parameters() {
    // Every parameter takes nothing that a variable of its type can hold
    // nothing for.
    assert_eq!(
        hover("name a; fn () { ref §f = fn (ref x, string s, array t, int i) -> 1; }"),
        "fn f(ref, string, array, number) -> number // inferred"
    );
    // A command might return no form and no array. It returns a string
    // where it is declared to return one, and what is a number as well is 0.
    let command = |call: &str| hover_fns(&format!("name a; fn () {{ {call}; }}"));
    assert_eq!(command("§GetSelf()"), "fn GetSelf() -> ref?");
    // The `?` of a parameter says that a call can leave it out, and nothing
    // of nothing: a parameter that is passed what might be nothing is its
    // kind.
    assert_eq!(command("§GetName()"), "fn GetName(ref?) -> string");
    assert_eq!(command("ref r = GetSelf(); §Foo(r)"), "fn Foo(ref) // inferred");
    assert!(command("§GetActorValue(\"Health\")").ends_with("-> number | ref"));
}

#[test]
fn names_of_block_types_are_names() {
    assert_eq!(hover("name a; fn () { int §GameMode = 1; }"), "number GameMode");
    assert_eq!(
        hover_fns("name a; fn () { int x = §MenuMode(1012); }"),
        "fn MenuMode(number?) -> number | ref"
    );
}

#[test]
fn the_parameter_of_a_block_is_a_form() {
    assert_eq!(hover("name a; OnActivate::§Foo {}"), "ref Foo // inferred");
    // Whatever the script declares with its name.
    assert_eq!(hover("name a; int Foo; OnActivate::§Foo { Foo; }"), "ref Foo // inferred");
    assert_eq!(hover("name a; int Foo; OnActivate::Foo { §Foo; }"), "number Foo");
    // A block that takes a number takes no name, so it says nothing of
    // one.
    assert_eq!(hover("name a; MenuMode::§Foo {}"), "any Foo");

    let mut db = Database::new();
    let source = db.add_source("test", false);
    db.add_form(source, "Player".into(), Ty::form(FormType::ACHR));
    assert_eq!(hover_db(&mut db, &["name a; OnActivate::§player {}"]), "ACHR player");

    // A form is what the block is for, and no command that has its name.
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", true);
    db.add_form(source, "GetSelf".into(), Ty::form(FormType::IDLE));
    assert_eq!(hover_db(&mut db, &["name a; OnActivate::§getself {}"]), "IDLE getself");
    let called = hover_db(&mut db, &["name a; fn () { ref x = §GetSelf(); }"]);
    assert!(called.starts_with("fn GetSelf("), "{called}");

    // A script is a form, which is all that the block says of it.
    let block = "name b; OnActivate::§a {}";
    assert_eq!(hover_files(&[block, "name a; GameMode {}"]), "SCPT a");
    assert_eq!(hover_files(&[block, "name a; fn (int x) {}"]), "fn a(number) // inferred");
}

#[test]
fn a_name_that_nothing_declares_is_what_it_is_assigned() {
    assert_eq!(hover("name a; fn () { §foo = 1; foo = 2; }"), "number foo // inferred");
}

#[test]
fn declared_variable_narrows_by_use() {
    assert_eq!(hover("name a; fn () { §x = 1; int y = x; }"), "number x // inferred");
}

#[test]
fn a_function_that_nothing_declares_is_what_it_is_called_with() {
    assert_eq!(
        hover("name a; fn () { int x = §Foo(\"s\", 1); }"),
        "fn Foo(string, number) -> number // inferred"
    );
}

#[test]
fn an_array_holds_what_its_elements_are_assigned() {
    assert_eq!(hover("name a; fn () { §b = Foo(); b[0] = \"\"; }"), "array<string> b // inferred");
}

#[test]
fn arrays_that_are_assigned_to_each_other_share_their_elements() {
    assert_eq!(
        hover("name a; fn () { array b; array §c = b; b[0] = \"\"; }"),
        "array<string>? c // inferred"
    );
}

#[test]
fn a_variable_shows_the_signature_of_its_lambda() {
    assert_eq!(
        hover("name a; fn () { ref §f = fn (ref x) -> 1; }"),
        "fn f(ref) -> number // inferred"
    );
}

#[test]
fn functions_need_proof() {
    // `a` only goes where a lambda also goes.
    let f = "ref f = fn () -> 1;";
    assert_eq!(hover(&format!("name s; fn () {{ {f} ref §a; ref b; b = a; b = f; }}")), "ref? a");
    assert_eq!(
        hover(&format!("name s; fn () {{ {f} ref a; ref §b; b = a; b = f; }}")),
        "(fn() -> number)? b // inferred"
    );
    assert_eq!(hover("name s; fn () { §a; b = a; b(1); }"), "fn a(number) // inferred");
}

#[test]
fn scripts_without_a_function_are_not_functions() {
    let user = "name b; fn () { ref s = §a; }";
    assert_eq!(hover_files(&[user, "name a; GameMode { }"]), "SCPT a");
}

#[test]
fn functions_are_one_of_the_values_a_variable_holds() {
    assert_eq!(
        hover("name s; fn () { §foo = fn () -> 1; foo = \"s\"; }"),
        "string | (fn() -> number) foo // inferred"
    );
}

#[test]
fn uses_that_disagree_are_conflicting_uses() {
    assert_eq!(
        hover("name a; fn () { §b = 1; string s = b; }"),
        "number b // inferred, conflicting uses"
    );
}

#[test]
fn the_fields_of_a_name_show_under_it() {
    assert_eq!(
        hover("name a; fn () { §q.count = 1; }"),
        "ref q // inferred\n.number count // inferred"
    );
}

#[test]
fn fields_are_spelled_as_they_are_first_used() {
    assert_eq!(
        hover("name a; fn () { §q.iStage = 1; q.ISTAGE = \"\"; }"),
        "ref q // inferred\n.number | string iStage // inferred"
    );
}

#[test]
fn inference_crosses_files_in_any_order() {
    let main = "name a; fn () { §foo; }";
    let writer = "name b; fn () { foo = 1; }";
    let reader = "name c; fn () { string s = foo; }";
    assert_eq!(hover_files(&[main, writer, reader]), hover_files(&[main, reader, writer]));
    assert_eq!(hover_files(&[main, writer]), "number foo // inferred");
}

#[test]
fn a_script_of_another_file_shows_as_its_function() {
    assert_eq!(
        hover_files(&["name a; fn () { §b(1); }", "name b; fn (int x) { return x; }"]),
        "fn b(number) -> number // inferred"
    );
}

#[test]
fn fields_are_not_scripts() {
    let script = "name b; fn (int x) { return x; }";
    assert_eq!(hover_files(&["name a; fn () { ref r; r.§b(1); }", script]), "any b");
    assert_eq!(hover_files(&["name a; fn () { ref r; r.§b; }", script]), "any b");
}

#[test]
fn editing_a_file_replaces_its_inference() {
    let mut db = Database::new();
    let main = "name a; fn () { §foo; }";
    assert_eq!(hover_db(&mut db, &[main, "name b; fn () { foo = 1; }"]), "number foo // inferred");
    assert_eq!(
        hover_db(&mut db, &[main, "name b; fn () { foo = \"\"; }"]),
        "string foo // inferred"
    );
}

fn hover_fns(text: &str) -> String {
    let mut db = Database::new();
    db.load_functions();
    hover_db(&mut db, &[text])
}

#[test]
fn generics_carry_bounds_through_declarations() {
    assert_eq!(
        hover_fns("name a; fn () { array §b = ar_Construct(\"array\"); ar_Append(b, \"\"); }"),
        "array<string> b // inferred"
    );
}

#[test]
fn ar_construct_shows_the_kind_it_makes() {
    assert_eq!(
        hover_fns("name a; fn () { array §b = ar_Construct(\"map\"); b[1] = \"\"; }"),
        "map<number, string> b // inferred"
    );
    assert_eq!(
        hover_fns("name a; fn () { array §b = ar_Construct(\"StringMap\"); b[\"k\"] = 1; }"),
        "map<string, number> b // inferred"
    );
    assert_eq!(
        hover_fns("name a; fn () { array b = ar_Construct(\"map\"); §b; }"),
        "map<number, any> b"
    );
}

#[test]
fn unknown_kinds_read_as_arrays() {
    assert_eq!(hover_fns("name a; fn () { string s; array §b = ar_Construct(s); }"), "array? b");
}

#[test]
fn string_keys_prove_a_map() {
    assert_eq!(
        hover("name a; fn () { §b = Foo(); b[\"k\"] = 1; }"),
        "map<string, number> b // inferred"
    );
}

#[test]
fn conflicting_kinds_are_conflicting_uses() {
    assert_eq!(
        hover_fns("name a; fn () { array b = ar_Construct(\"stringmap\"); §b; b[0] = 1; }"),
        "map<string, number> b // inferred, conflicting uses"
    );
}

#[test]
fn literals_show_on_values_but_not_inferred_types() {
    assert_eq!(hover("name a; fn () { string s = \"x\"; §s; }"), "\"x\" s");
    assert_eq!(hover("name a; fn () { §foo = \"x\"; foo = \"y\"; }"), "string foo // inferred");
}

#[test]
fn pairs_are_one_of_the_values_a_variable_holds() {
    assert_eq!(hover("name a; fn () { §foo = 1::2; }"), "pair<number, number> foo // inferred");
    assert_eq!(
        hover("name a; fn () { §foo = 1::2; foo = \"s\"; }"),
        "string | pair<number, number> foo // inferred"
    );
}

#[test]
fn literals_show_as_they_are_spelled() {
    assert_eq!(hover("name a; fn () { string s = \"Hello\"; §s; }"), "\"Hello\" s");
    assert_eq!(hover_fns("name a; fn () { string t = TypeOf(1); §t; }"), "\"Number\" t");
}

#[test]
fn arrays_need_proof() {
    // `a` only goes where an array also goes.
    assert_eq!(hover("name s; fn () { §a; b = a; b = [1]; }"), "any a");
    assert_eq!(hover("name s; fn () { a; §b; b = a; b = [1]; }"), "array<number> b // inferred");
    assert_eq!(hover("name s; fn () { §a; b = a; b[0] = 1; }"), "array<number> a // inferred");
}

#[test]
fn a_command_shows_the_values_that_what_it_returns_goes_by() {
    // A declaration that is longer than a line has a line for each arm.
    let construct = r#"
fn ar_Construct<K: string>(K) -> match K {
    "array" => array<any>?,
    "map" => map<number, any>?,
    "stringmap" => map<string, any>?,
    _ => array<any>?,
}"#;
    assert_eq!(hover_fns("name a; fn () { §ar_Construct(\"map\"); }"), construct.trim_start());
    let type_of = r#"
fn TypeOf<T>(T) -> match T {
    bool | number => "Number",
    string => "String",
    ref => "Form",
    array<any> => "<Bad Array>" | "Array",
    map<number, any> => "<Bad Array>" | "Map",
    map<string, any> => "<Bad Array>" | "StringMap",
    _ => "NULL",
}"#;
    assert_eq!(hover_fns("name a; fn () { §TypeOf(1); }"), type_of.trim_start());
    // The name is the one that the script calls it by.
    assert!(hover_fns("name a; fn () { §TYPEOF(1); }").starts_with("fn TYPEOF<T>(T)"));
}

#[test]
fn a_command_shows_every_value_that_it_is_declared_for() {
    // The values of a bound say what the command takes, and a type that
    // stood for them would not.
    let equipped = r#"
fn GetEquippedObject<S: 0..19>(S) -> match S {
    5 => ARMO | WEAP | none,
    _ => ARMO?,
}"#;
    assert_eq!(
        hover_fns("name a; fn () { ref rf; rf.§GetEquippedObject(5); }"),
        equipped.trim_start()
    );
}

#[test]
fn a_generic_command_shows_its_type_parameters() {
    assert_eq!(
        hover_fns("name a; fn () { array b; §ar_Append(b, 1); }"),
        "fn ar_Append<T>(array<T>, T) -> number"
    );
    assert_eq!(
        hover_fns("name a; fn () { array b; §ar_MapTo(b, fn (array x) -> 1); }"),
        "fn ar_MapTo<K, V, R>(map<K, V>, fn(map<string, V>) -> R) -> map<K, R>?"
    );
    let map = r#"
fn ar_Map<K: bool | number | string, V>(pair<K, V>, pair<any, V>...) -> match K {
    bool | number => map<number, V>?,
    string => map<string, V>?,
}"#;
    assert_eq!(hover_fns("name a; fn () { §ar_Map(1::2); }"), map.trim_start());
}

#[test]
fn what_takes_the_rest_takes_the_arguments_of_a_call_of_a_value_too() {
    // The arguments are no parameters of their own before it. A variable
    // holds the function of no one call, with its type parameters as all
    // that they can be.
    let hover = |text: &str| {
        // A form is the function of each signature: a command is no value.
        let mut db = Database::new();
        let source = db.add_source("test", false);
        let signatures =
            ["Listed<T>(T...) -> array<T>", "Later(number, ref, number?, any...) -> number"];
        for decl in crate::hir::decl::parse_signatures(&signatures) {
            db.add_form(source, decl.name.clone(), decl.ty());
        }
        hover_db(&mut db, &[text])
    };
    assert_eq!(
        hover("name a; fn () { ref §f = Listed; f(1, \"s\"); }"),
        "fn f(any...) -> array<any>? // inferred"
    );
    assert_eq!(
        hover("name a; fn () { ref §f = Later; f(1, g, 2, \"s\", 3); }"),
        "fn f(number, ref, number?, any...) -> number // inferred"
    );
}

#[test]
fn a_command_marks_the_parameters_that_a_call_can_leave_out() {
    assert_eq!(hover_fns("name a; fn () { §ar_List(1, 2); }"), "fn ar_List<T>(T...) -> array<T>?");
    assert_eq!(
        hover_fns("name a; fn () { §ar_Resize(x, 1); }"),
        "fn ar_Resize<T>(array<T>, number, T?) -> number"
    );
    assert_eq!(
        hover_fns("name a; fn () { §CallAfterSeconds(1, f); }"),
        "fn CallAfterSeconds(number, ref, number?, any...) -> number"
    );
}

/// The hover in a workspace that knows the commands, and the functions of
/// some signatures.
fn hover_generic(signatures: &[&str], text: &str) -> String {
    let mut db = Database::new();
    db.load_functions();
    let source = db.add_source("test", false);
    for decl in crate::hir::decl::parse_signatures(signatures) {
        db.add_test_fn(source, decl);
    }
    hover_db(&mut db, &[text])
}

#[test]
fn what_is_passed_for_a_type_parameter_is_in_what_is_returned() {
    // The argument is known after the call, and no sooner.
    let nest = ["Nest<T>(T) -> array<array<T>>"];
    assert_eq!(
        hover_generic(&nest, "name a; fn () { §c = Nest(x); x = 1; }"),
        "array<array<number>> c // inferred"
    );
    assert_eq!(
        hover_generic(&nest, "name a; fn () { c = Nest(x); x = 1; §d = c[0]; }"),
        "array<number> d // inferred"
    );
    let later = ["Later<T>(T) -> fn() -> T"];
    assert_eq!(
        hover_generic(&later, "name a; fn () { §c = Later(x); x = 1; }"),
        "fn c() -> number // inferred"
    );
    let or = ["Or<T>(T) -> T|string"];
    assert_eq!(
        hover_generic(&or, "name a; fn () { §c = Or(x); x = 1; }"),
        "number | string c // inferred"
    );
}

#[test]
fn the_bound_of_a_type_parameter_bounds_what_is_passed_for_it() {
    let num = ["Num<T: number|string>(T) -> T"];
    assert_eq!(
        hover_generic(&num, "name a; fn () { §x; Num(x); }"),
        "number | string x // inferred"
    );
    assert_eq!(
        hover_generic(&num, "name a; fn () { §Num(1); }"),
        "fn Num<T: number | string>(T) -> T"
    );
}

#[test]
fn several_arms_that_fit_return_what_each_does_of_the_arguments() {
    assert_eq!(
        hover_fns("name a; fn () { §c = ar_Map(k::1); }"),
        "map<number | string, number> c // inferred"
    );
}

#[test]
fn an_argument_that_a_type_goes_by_is_bounded_like_any_other() {
    assert_eq!(hover_fns("name a; fn () { §x; ar_Construct(x); }"), "string x // inferred");
}

#[test]
fn strings_passed_by_id_are_not_conflicting_uses() {
    assert_eq!(
        hover_fns("name a; fn () { ref r; string §s; r.GetEquippedObject(s); }"),
        "string? s"
    );
    assert_eq!(hover_fns("name a; fn () { array a; string §s; ar_Resize(a, s); }"), "string? s");
}

#[test]
fn generic_returns_read_their_argument() {
    assert_eq!(
        hover_fns("name a; fn () { array b; b[0] = \"\"; §c = ar_Copy(b); }"),
        "array<string> c // inferred"
    );
}

#[test]
fn lambda_iterators_read_the_array() {
    assert_eq!(
        hover_fns(
            "name a; fn () { array b; b[0] = \"\"; ar_ForEach(b, fn (array iter) { §x = *iter; \
             }); }"
        ),
        "string x // inferred"
    );
}

#[test]
fn declared_functions_get_no_type_variable() {
    assert_eq!(hover_fns("name a; fn () { x = 1; §IsActor(x); }"), "fn IsActor() -> bool");
}

#[test]
fn call_connects_arguments_to_the_callee() {
    assert_eq!(
        hover_fns("name a; fn () { ref §f = fn (int x) -> \"\"; call(f, 2); }"),
        "fn f(number) -> string // inferred"
    );
    assert_eq!(hover_fns("name a; fn () { §g; call(g, 2); }"), "fn g(number) // inferred");
}

#[test]
fn function_parameters_prove_a_function() {
    let hover = hover_fns("name a; fn () { array b; §g; ar_ForEach(b, g); }");
    assert!(hover.starts_with("fn g("), "{hover}");
}

#[test]
fn method_receivers_are_bounded() {
    assert_eq!(hover_fns("name a; fn () { §x.GetDead(); }"), "Actor x // inferred");
}

#[test]
fn plugin_forms_show_their_type() {
    let mut db = Database::new();
    let source = db.add_source("test", true);
    db.add_form(source, "MyCell".into(), Ty::form(FormType::CELL));
    assert_eq!(hover_db(&mut db, &["name a; fn () { §mycell; }"]), "CELL mycell");
}

#[test]
fn same_named_unknowns_share_bounds_case_insensitively() {
    assert_eq!(hover("name a; fn () { §Foo; foo = 1; }"), "number Foo // inferred");
}

/// The hovers at the markers of one script, one for each, in a workspace
/// that has the other scripts.
fn hovers(script: &str, others: &[&str]) -> Vec<String> {
    hovers_db(Database::new, script, others)
}

fn hovers_db(db: impl Fn() -> Database, script: &str, others: &[&str]) -> Vec<String> {
    let marks = script.matches('§').count();
    let hover = |n: usize| {
        // All but one of the markers go.
        let parts = script.split('§').collect::<Vec<_>>();
        let text = [parts[..=n].concat(), parts[n + 1..].concat()].join("§");
        let files = [&[text.as_str()], others].concat();
        hover_db(&mut db(), &files)
    };
    (0..marks).map(hover).collect()
}

const IDENT: &str = "name Ident; fn (array x) { return x; }";

#[test]
fn a_call_returns_what_it_passes_and_not_what_another_call_does() {
    let script = "name a; fn () { §ns = Ident([1]); §ss = Ident([\"s\"]); }";
    assert_eq!(hovers(script, &[IDENT]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
    ]);
    // A command that calls a function is a call of it like any other.
    let script = "name a; fn () { §ns = call(Ident, [1]); §ss = call(Ident, [\"s\"]); }";
    let commands = || {
        let mut db = Database::new();
        db.load_functions();
        db
    };
    assert_eq!(hovers_db(commands, script, &[IDENT]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
    ]);
}

#[test]
fn a_function_shows_what_all_of_its_calls_pass() {
    let script = "name a; fn () { ns = §Ident([1]); ss = Ident([\"s\"]); }";
    assert_eq!(hovers(script, &[IDENT]), [
        "fn Ident(array<number | string>) -> array<number | string> // inferred"
    ]);
    let ident = "name Ident; fn (array §x) { return x; }";
    let script = "name a; fn () { ns = Ident([1]); ss = Ident([\"s\"]); }";
    assert_eq!(hovers(ident, &[script]), ["array<number | string> x // inferred"]);
}

#[test]
fn a_use_of_what_a_call_returns_is_one_of_what_that_call_passes() {
    let script = "name a; fn () { Ident(§p)[0] - 1; Ident(§q)[0] + \"s\"; Ident(§r); }";
    assert_eq!(hovers(script, &[IDENT]), [
        "array<number> p // inferred",
        "array<string> q // inferred",
        "array r // inferred",
    ]);
    // What a function does with a parameter is done with it at every call.
    let less = "name Less; fn (array xs) { return xs[0] - 1; }";
    let script = "name a; fn () { §n = Less(§p); Less(§q); }";
    assert_eq!(hovers(script, &[less]), [
        "number n // inferred",
        "array<number> p // inferred",
        "array<number> q // inferred",
    ]);
}

#[test]
fn a_call_in_a_function_is_one_of_each_call_of_that_function() {
    // The calls of `Ident` in `Twice` pass what the calls of `Twice` do.
    let twice = "name Twice; fn (array x) { return Ident(Ident(x)); }";
    let script = "name a; fn () { §ns = Twice([1]); §ss = Twice([\"s\"]); §bs = Ident([true]); }";
    assert_eq!(hovers(script, &[twice, IDENT]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
        "array<bool> bs // inferred",
    ]);
    // A function that calls itself is no different.
    let last = "name Last; fn (array x, int n) { if (n > 0) { return Last(x, n - 1); } return x; }";
    let script = "name a; fn () { §ns = Last([1], 3); §ss = Last([\"s\"], 3); }";
    assert_eq!(hovers(script, &[last]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
    ]);
}

#[test]
fn the_parts_of_what_a_call_passes_are_of_that_call() {
    let wrap = "name Wrap; fn (array x) { return [x]; }";
    let first = "name First; fn (array xs) { return xs[0]; }";
    let script = "name a; fn () { §ns = Wrap([1]); §ss = Wrap([\"s\"]); §n = First([1]); §s = \
                  First(Wrap([\"s\"])); }";
    assert_eq!(hovers(script, &[wrap, first]), [
        "array<array<number>> ns // inferred",
        "array<array<string>> ss // inferred",
        "number n // inferred",
        "array<string> s // inferred",
    ]);
    // What a function stores in an array that it is passed is in the array
    // of that call.
    let put = "name Put; fn (array xs, array x) { xs[0] = x[0]; }";
    let script =
        "name a; fn () { array §ns = []; array §ss = []; Put(ns, [1]); Put(ss, [\"s\"]); }";
    assert_eq!(hovers(script, &[put]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
    ]);
}

#[test]
fn a_function_that_a_call_passes_is_called_with_what_that_call_passes() {
    let apply = "name Apply; fn (ref f, array x) { return f(x); }";
    let script = "name a; fn () { §ns = Apply(fn (array y) -> y, [1]); §ss = Apply(fn (array §y) \
                  -> y, [\"s\"]); }";
    assert_eq!(hovers(script, &[apply]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
        "array<string> y // inferred",
    ]);
}

#[test]
fn a_function_that_is_passed_by_its_name_is_one_of_where_it_is_passed() {
    let apply = "name Apply; fn (ref f, array x) { return f(x); }";
    let ns_ss_bs = [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
        "array<bool> bs // inferred",
    ];
    // The one function is called with what each call of `Apply` passes, and
    // a call of its own is none of theirs.
    let script = "name a; fn () { §ns = Apply(Ident, [1]); §ss = Apply(Ident, [\"s\"]); §bs = \
                  Ident([true]); }";
    assert_eq!(hovers(script, &[apply, IDENT]), ns_ss_bs);
    // A variable that is declared as a function is passed like a script.
    let script = "name a; fn () { ref id = fn (array x) -> x; §ns = Apply(id, [1]); §ss = \
                  Apply((id), [\"s\"]); §bs = id([true]); }";
    assert_eq!(hovers(script, &[apply]), ns_ss_bs);
    // And a command that calls a function passes it on like any other.
    let script = "name a; fn () { §ns = call(Apply, Ident, [1]); §ss = call(Apply, Ident, \
                  [\"s\"]); §bs = call(Ident, [true]); }";
    let commands = || {
        let mut db = Database::new();
        db.load_functions();
        db
    };
    assert_eq!(hovers_db(commands, script, &[apply, IDENT]), ns_ss_bs);

    // A function that passes itself on is no different.
    let deep = "name Deep; fn (array x) { if (x[0]) { return Apply(Deep, x); } return x; }";
    let script = "name a; fn () { §ns = Deep([1]); §ss = Deep([\"s\"]); }";
    assert_eq!(hovers(script, &[apply, deep]), ns_ss_bs[..2]);
}

#[test]
fn a_function_that_is_passed_on_is_one_function_from_there() {
    let both = "array<number | string>";
    // A variable that is given the function holds the one of that place,
    // whatever calls it.
    let script = "name a; fn () { ref id = fn (array x) -> x; ref held = id; §ns = held([1]); §ss \
                  = held([\"s\"]); §bs = id([true]); }";
    assert_eq!(hovers(script, &[]), [
        format!("{both} ns // inferred"),
        format!("{both} ss // inferred"),
        "array<bool> bs // inferred".to_string(),
    ]);
    // The name of the function shows what all of its calls pass, wherever
    // it is.
    let apply = "name Apply; fn (ref f, array x) { return f(x); }";
    let script = "name a; fn () { ns = Apply(§Ident, [1]); ss = Apply(Ident, [\"s\"]); }";
    assert_eq!(hovers(script, &[apply, IDENT]), [format!(
        "fn Ident({both}) -> {both} // inferred"
    )]);
}

#[test]
fn a_variable_that_outlives_a_call_holds_what_every_call_stores() {
    let both = "array<number | string>";
    // A variable of the script is there for the next call, and holds nothing
    // at the first.
    let keep =
        "name Keep; array last; fn (array x) { array before = last; last = x; return before; }";
    let script = "name a; fn () { §ns = Keep([1]); §ss = Keep([\"s\"]); }";
    assert_eq!(hovers(script, &[keep]), [
        format!("{both}? ns // inferred"),
        format!("{both}? ss // inferred"),
    ]);
    // So is one that a function of the function names.
    let later = "name Later; fn (array x) { ref get = fn () -> x; return get; }";
    let script = "name a; fn () { §f = Later([1]); §g = Later([\"s\"]); }";
    assert_eq!(hovers(script, &[later]), [
        format!("fn f() -> {both} // inferred"),
        format!("fn g() -> {both} // inferred"),
    ]);
    // And what an unknown name holds.
    let stash = "name Stash; fn (array x) { Stashed = x; return Stashed; }";
    let script = "name a; fn () { §ns = Stash([1]); §ss = Stash([\"s\"]); }";
    assert_eq!(hovers(script, &[stash]), [
        format!("{both} ns // inferred"),
        format!("{both} ss // inferred"),
    ]);
}

#[test]
fn a_variable_that_is_declared_as_a_function_is_called_like_one() {
    let script = "name a; fn () { ref id = fn (array x) -> x; §ns = id([1]); §ss = id([\"s\"]); \
                  fn pick(array x, array y) { return x; } §bs = pick([true], [1]); §ts = \
                  pick([\"s\"], [1]); }";
    assert_eq!(hovers(script, &[]), [
        "array<number> ns // inferred",
        "array<string> ss // inferred",
        "array<bool> bs // inferred",
        "array<string> ts // inferred",
    ]);
}

#[test]
fn a_variable_that_holds_a_function_is_one_function_at_every_call() {
    // What is stored in a variable later might be a function that the
    // script was passed, which is called with more than the call passes.
    let script = "name a; fn (ref g) { ref id = fn (array x) -> x; id = g; §ns = id([1]); §ss = \
                  id([\"s\"]); }";
    assert_eq!(hovers(script, &[]), [
        "array<number | string> ns // inferred",
        "array<number | string> ss // inferred",
    ]);
    // And is passed as the one function that it holds.
    let apply = "name Apply; fn (ref f, array x) { return f(x); }";
    let script = "name a; fn (ref g) { ref id = fn (array x) -> x; id = g; §ns = Apply(id, [1]); \
                  §ss = Apply(id, [\"s\"]); }";
    assert_eq!(hovers(script, &[apply]), [
        "array<number | string> ns // inferred",
        "array<number | string> ss // inferred",
    ]);
}

#[test]
fn a_variable_of_the_script_is_one_function_at_every_call() {
    // Another script can store a function in it.
    let script = "name a; ref id = fn (array x) -> x; fn () { §ns = id([1]); §ss = id([\"s\"]); }";
    assert_eq!(hovers(script, &[]), [
        "array<number | string> ns // inferred",
        "array<number | string> ss // inferred",
    ]);
}

#[test]
fn a_name_that_nothing_declares_is_called_like_before() {
    let script = "name a; fn () { §Unknown(1); Unknown(\"s\") + 1; }";
    assert_eq!(hovers(script, &[]), ["fn Unknown(number | string) -> number // inferred"]);
}
