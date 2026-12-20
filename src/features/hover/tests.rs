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
    assert_eq!(command("§GetName()"), "fn GetName(ref) -> string");
    assert!(command("§GetActorValue(\"Health\")").ends_with("-> number | ref"));
}

#[test]
fn names_of_block_types_are_names() {
    assert_eq!(hover("name a; fn () { int §GameMode = 1; }"), "number GameMode");
    assert_eq!(
        hover_fns("name a; fn () { int x = §MenuMode(1012); }"),
        "fn MenuMode(number) -> number | ref"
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
fn overloads_show_as_their_union() {
    assert_eq!(
        hover_fns("name a; fn () { §ar_Construct(\"map\"); }"),
        "fn ar_Construct(string) -> array?"
    );
}

#[test]
fn arguments_to_overloads_are_bounded() {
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
