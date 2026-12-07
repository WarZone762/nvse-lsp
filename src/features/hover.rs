use tower_lsp_server::gen_lsp_types::*;

use crate::{
    ast::AstNode,
    db::{Lookup, fold_name},
    doc::Doc,
    hir::{
        Expr, HirNode,
        constraint::{ExprTy, TvRoot, TyVar},
        solve::ResolvedTy,
        ty::Symbol,
    },
};

impl Doc<'_> {
    pub fn hover(&self, pos: Position) -> Option<Hover> {
        let token = self.hir.node.syntax().token_at_offset(self.offset_at(pos))?;
        let (name, expr_ty) = self.hover_target(self.syntax_to_hir(token.parent()?)?)?;

        let resolved = self.db.solution.resolve(&expr_ty.ty, expr_ty.tv.as_ref());
        let mut string = resolved.ty.to_string_with_name(&name);

        string.push_str(label(&resolved));
        for (field, resolved) in self.db.solution.fields(expr_ty.tv.as_ref()) {
            string.push_str(&format!(
                "\n.{}{}",
                resolved.ty.to_string_with_name(&field),
                label(&resolved)
            ));
        }

        Some(Hover {
            contents: Contents::MarkupContent(MarkupContent {
                kind: MarkupKind::Markdown,
                value: code_block(&string),
            }),
            range: Some(Range::new(
                self.pos_at(token.offset),
                self.pos_at(token.offset + token.len),
            )),
        })
    }

    fn hover_target(&self, node: HirNode) -> Option<(String, ExprTy)> {
        match node {
            HirNode::Expr(x) => {
                let Expr::NameRef(name) = x.lookup(&self.script_db) else { return None };
                let expr_ty = self.types.get(&x)?;
                // A form from a plugin proves nothing, but still has a type to
                // show.
                let form = match self.resolve(node) {
                    Some(Symbol::Form(name)) if expr_ty.ty.is_any() => {
                        let form = self.db.forms.get(&fold_name(&name));
                        form.map(|x| ExprTy::new(x.ty.clone(), None))
                    }
                    _ => None,
                };
                Some((name.name.clone(), form.unwrap_or_else(|| expr_ty.clone())))
            }
            HirNode::Name(x) => {
                let name = x.lookup(&self.script_db).name.clone();

                let tv = if self.hir.name == Some(x) {
                    TyVar::global(&name)
                } else {
                    TyVar::new(TvRoot::Local(self.file_id, x))
                };

                Some((name, ExprTy::new(x.type_(self), Some(tv))))
            }
            _ => None,
        }
    }
}

/// The language of a script as the editors know it, which is what they
/// color a block of code by.
const LANGUAGE: &str = "nvsescript";

/// A text as a block of code in markdown, which a client shows as it is
/// written. On its own, the `<number>` of `array<number>` reads as a tag,
/// which VS Code leaves out, and the lines of a text run into one.
fn code_block(text: &str) -> String {
    // The fence is longer than every run of backticks in what it holds.
    let backticks = text.split(|x| x != '`').map(str::len).max().unwrap_or(0);
    let fence = "`".repeat(backticks.max(2) + 1);

    format!("{fence}{LANGUAGE}\n{text}\n{fence}")
}

/// What there is to say of a type besides what it is, as a comment of the
/// script's language: a client colors the text as a script, where a word
/// before a parenthesis would be a function that is called.
fn label(resolved: &ResolvedTy) -> &'static str {
    match (resolved.inferred, resolved.conflict) {
        (_, true) => " // inferred, conflicting uses",
        (true, false) => " // inferred",
        (false, false) => "",
    }
}

#[cfg(test)]
mod test {
    use tower_lsp_server::gen_lsp_types::{Contents, MarkupKind, Position, TextDocumentItem, Uri};

    use super::code_block;
    use crate::{
        db::{Database, FileId},
        features::test::workspace,
        game_data::FormType,
        hir::ty::Ty,
    };

    const MARKER: char = '§';

    fn add_doc(db: &mut Database, name: usize, text: &str) -> FileId {
        db.add_doc(TextDocumentItem {
            uri: Uri::parse(&format!("file://f{name}")).unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        })
    }

    fn hover_files(files: &[&str]) -> String {
        let mut db = Database::new();
        hover_db(&mut db, files)
    }

    pub fn hover_db(db: &mut Database, files: &[&str]) -> String {
        let main = add_doc(db, 0, &files[0].replace(MARKER, ""));
        for (i, file) in files.iter().enumerate().skip(1) {
            add_doc(db, i, file);
        }
        for _ in db.analyze_workspace() {}

        let before = &files[0][..files[0].find(MARKER).expect("no marker")];
        let line = before.matches('\n').count() as u32;
        let character = before.rsplit('\n').next().unwrap().encode_utf16().count() as u32;
        let hover = db.doc(main).hover(Position { line, character }).expect("no hover");
        let Contents::MarkupContent(content) = hover.contents else {
            panic!("unexpected hover {:?}", hover.contents)
        };
        assert_eq!(content.kind, MarkupKind::Markdown);

        // The text is all there is in the block of code.
        let text =
            content.value.strip_prefix("```nvsescript\n").and_then(|x| x.strip_suffix("\n```"));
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
        let arm =
            |arm: &str| hover(&format!("name a; fn () {{ string s; match (s) {{ {arm} }} }}"));
        assert_eq!(arm("§n: n == \"b\" -> {}"), "string n // inferred");
        assert_eq!(arm("n: §n == \"b\" -> {}"), "string n");
        assert_eq!(arm("n: n == \"b\" -> { §n; }"), "string n");
        // An arm without a name doesn't declare one.
        assert_eq!(arm("§n -> {}"), "any n");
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
    fn null_says_nothing_about_a_variable() {
        assert_eq!(hover("name a; fn () { ref §r = null; }"), "ref r");
        assert_eq!(hover("name a; fn () { int §x = null; }"), "number x");
        assert_eq!(hover("name a; fn () { §g = null; if (g == NULL) {} }"), "any g");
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
    fn undeclared_global() {
        assert_eq!(hover("name a; fn () { §foo = 1; foo = 2; }"), "number foo // inferred");
    }

    #[test]
    fn declared_variable_narrows_by_use() {
        assert_eq!(hover("name a; fn () { §x = 1; int y = x; }"), "number x // inferred");
    }

    #[test]
    fn unknown_function_signature() {
        assert_eq!(
            hover("name a; fn () { int x = §Foo(\"s\", 1); }"),
            "fn Foo(string, number) -> number // inferred"
        );
    }

    #[test]
    fn array_elements() {
        assert_eq!(
            hover("name a; fn () { §b = Foo(); b[0] = \"\"; }"),
            "array<string> b // inferred"
        );
    }

    #[test]
    fn aliased_array_elements() {
        assert_eq!(
            hover("name a; fn () { array b; array §c = b; b[0] = \"\"; }"),
            "array<string> c // inferred"
        );
    }

    #[test]
    fn lambda_params_and_returns() {
        assert_eq!(
            hover("name a; fn () { ref §f = fn (ref x) -> 1; }"),
            "fn f(ref) -> number // inferred"
        );
    }

    #[test]
    fn functions_need_proof() {
        // `a` only goes where a lambda also goes.
        let f = "ref f = fn () -> 1;";
        assert_eq!(
            hover(&format!("name s; fn () {{ {f} ref §a; ref b; b = a; b = f; }}")),
            "ref a"
        );
        assert_eq!(
            hover(&format!("name s; fn () {{ {f} ref a; ref §b; b = a; b = f; }}")),
            "fn b() -> number // inferred"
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
    fn conflicting_inference() {
        assert_eq!(
            hover("name a; fn () { §b = 1; string s = b; }"),
            "number b // inferred, conflicting uses"
        );
    }

    #[test]
    fn fields() {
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
    fn user_functions_across_files() {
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
        assert_eq!(
            hover_db(&mut db, &[main, "name b; fn () { foo = 1; }"]),
            "number foo // inferred"
        );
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
        assert_eq!(hover_fns("name a; fn () { string s; array §b = ar_Construct(s); }"), "array b");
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
        assert_eq!(
            hover("name s; fn () { a; §b; b = a; b = [1]; }"),
            "array<number> b // inferred"
        );
        assert_eq!(hover("name s; fn () { §a; b = a; b[0] = 1; }"), "array<number> a // inferred");
    }

    #[test]
    fn overloads_show_as_their_union() {
        assert_eq!(
            hover_fns("name a; fn () { §ar_Construct(\"map\"); }"),
            "fn ar_Construct(string) -> array"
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
            "string s"
        );
        assert_eq!(hover_fns("name a; fn () { array a; string §s; ar_Resize(a, s); }"), "string s");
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
                "name a; fn () { array b; b[0] = \"\"; ar_ForEach(b, fn (array iter) { §x = \
                 *iter; }); }"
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
}
