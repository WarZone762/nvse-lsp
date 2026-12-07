use std::iter;

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::{
    CompletionItem, CompletionItemKind, CompletionList, CompletionResponse, Position,
};

use crate::{
    ast::{self, AstNode},
    db::{FileId, Global, Lookup, NameId, NamePos, fold_name},
    doc::Doc,
    hir::{
        constraint::TyVar,
        ty::{Symbol, Ty},
    },
    syntax_node::{NodeKind, Token, TokenKind},
};

/// The most global names in a response. There are far more of them than a
/// list has a use for, so the client is told to ask again as the name is
/// typed.
const MAX_GLOBALS: usize = 1000;

/// Where a name goes in a list. The client shows the names in this order,
/// and the global ones are cut in it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Rank {
    /// A variable in scope, or a field of what is left of a `.`.
    Local,
    /// A global name that is likely to be meant where the name is typed.
    Likely,
    /// The other global names.
    Rest,
}

impl Doc<'_> {
    pub fn completion(&self, pos: Position) -> Option<CompletionResponse> {
        let offset = self.offset_at(pos);
        // The token that the cursor is in or right after, which is where a
        // name is typed.
        let root = self.hir.node.syntax();
        let token = offset.checked_sub(1).and_then(|x| root.token_at_offset(x));

        let is_text = |x: &Token| {
            matches!(x.kind, TokenKind::COMMENT | TokenKind::STR_SHARD | TokenKind::NUMBER)
        };
        if token.is_some_and(is_text) {
            return None;
        }

        // What is typed of the name, which can be a keyword so far.
        let word_token = token.filter(|x| is_word(x.kind));
        let word = word_token.map(|x| {
            let text = x.text(&self.text);
            // The offsets count characters, which aren't all one byte long.
            let typed = (offset - x.offset) as usize;
            text.char_indices().nth(typed).map_or(text, |(end, _)| &text[..end])
        });
        let prefix = fold_name(word.unwrap_or(""));

        // What the name follows, comments and whitespace aside: the token at
        // the cursor, unless that is the name, or one of the tokens before it.
        let is_code = |x: &Token| !matches!(x.kind, TokenKind::WHITESPACE | TokenKind::COMMENT);
        let here = token.filter(|x| word.is_none() && is_code(x));
        let mut before = iter::successors(token.and_then(|x| x.prev_token()), |x| x.prev_token())
            .filter(|x| is_code(x));
        let first = if here.is_none() { before.next() } else { None };
        let prev = here.or(first.as_deref());

        let (mut items, (globals, is_incomplete)) = match prev.filter(|x| x.kind == TokenKind::DOT)
        {
            Some(dot) => {
                // A `.` after a number is where its fraction starts. The
                // digits before it are a name to the lexer until the
                // fraction is typed.
                let is_number = |x: &Token| match x.kind {
                    TokenKind::NUMBER => true,
                    TokenKind::IDENT => x.text(&self.text).bytes().all(|c| c.is_ascii_digit()),
                    _ => false,
                };
                if before.next().is_some_and(|x| is_number(&x)) {
                    return None;
                }
                // The name after a `.` is a field, or a command that is
                // called on a reference. A variable is neither.
                let fields = self.fields(dot, &prefix);
                // The client selects one of the names of the best rank that
                // has what is typed, which is the commands without a field.
                let no_field = fields.iter().all(|x| x.preselect.is_none());
                let rank = |x: &Global<'_>| self.command_rank(x);
                let (commands, _) = self.globals(&prefix, NamePos::Method, rank, no_field);
                // Which names those are changes with what is typed, so the
                // client is to ask again however few names there are.
                (fields, (commands, true))
            }
            // The whitespace that a script ends with isn't in anything that
            // the script leaves open, unlike the token before it.
            None => {
                // There are more forms of plugins than of everything else.
                let rank = |x: &Global<'_>| {
                    Some(if self.is_plugin_form(x) { Rank::Rest } else { Rank::Likely })
                };
                // A name is typed before the arguments that make a call of
                // it, so that it is what it would be with them.
                let globals = self.globals(&prefix, NamePos::Callee, rank, false);
                (self.locals(word_token.or(prev)), globals)
            }
        };
        items.extend(globals);

        let list = CompletionList { is_incomplete, items, ..Default::default() };
        Some(CompletionResponse::CompletionList(list))
    }

    /// The names that the scopes a token leaves open declare. A name hides
    /// the ones that the scopes further out declare.
    fn locals(&self, token: Option<&Token>) -> Vec<CompletionItem> {
        let mut symbols: Vec<(&String, &Symbol)> = vec![];
        let mut nodes = token.into_iter().flat_map(|x| x.ancestors()).peekable();

        // A `}` closes its block, and with it what the block is the body of.
        if token.is_some_and(|x| x.kind == TokenKind::RBRACK)
            && nodes.next_if(|x| x.kind == NodeKind::BLOCK_STMT).is_some()
        {
            nodes.next_if(|x| x.kind != NodeKind::BLOCK_STMT);
        }

        for node in nodes {
            let Some(scope) = self.script_db.scope(&node) else { continue };
            let visible = scope.map.iter().filter(|x| symbols.iter().all(|y| y.0 != x.0));
            symbols.extend(visible.collect_vec());
        }

        let items = symbols.into_iter().filter_map(|(name, x)| match x {
            Symbol::Local(file_id, x) => {
                Some(self.declared(name.clone(), *file_id, *x, Rank::Local))
            }
            Symbol::Command(_) | Symbol::Form(_) | Symbol::Unknown(_) => None,
        });
        items.collect()
    }

    /// The fields that the uses of what is left of a `.` say it has, apart
    /// from the one that is being typed. The ones that start with what is
    /// typed are for the client to select one of.
    fn fields(&self, dot: &Token, typed: &str) -> Vec<CompletionItem> {
        let lhs = dot.parent().and_then(ast::FieldExpr::cast).and_then(|x| x.lhs());
        let lhs = lhs.and_then(|x| self.expr_to_hir(&x));
        let base = lhs.and_then(|x| self.field_base(x, self.types.get(&x)?));
        let fields = self.db.solution.fields(base.as_ref());

        let fields = fields.into_iter().filter(|x| !x.0.eq_ignore_ascii_case(typed));
        let items = fields.map(|(name, resolved)| CompletionItem {
            kind: Some(CompletionItemKind::Field),
            detail: Some(resolved.ty.to_string_with_name(&name)),
            sort_text: Some(sort_text(Rank::Local, &name)),
            preselect: fold_name(&name).starts_with(typed).then_some(true),
            label: name,
            ..Default::default()
        });
        items.collect()
    }

    /// The first of the global names that start with a prefix and have a
    /// rank, and whether there are more of them. Each is what it is in a
    /// position. The ones of the best rank there is can be for the client to
    /// select one of.
    fn globals(
        &self,
        prefix: &str,
        pos: NamePos,
        rank: impl Fn(&Global<'_>) -> Option<Rank>,
        select_best: bool,
    ) -> (Vec<CompletionItem>, bool) {
        let globals = self.db.globals(prefix, pos).filter(|(key, global)| {
            // A name that nothing declares is only known by its uses, and
            // the one that is being typed is a use.
            !(*key == prefix && matches!(global, Global::Unknown(_)))
        });
        let ranked = globals.filter_map(|(key, global)| Some((rank(&global)?, key, global)));
        let first = ranked.k_smallest_by(MAX_GLOBALS + 1, |a, b| (a.0, a.1).cmp(&(b.0, b.1)));
        let mut globals = first.collect_vec();

        let is_incomplete = globals.len() > MAX_GLOBALS;
        globals.truncate(MAX_GLOBALS);
        let best = globals.first().map(|x| x.0).filter(|_| select_best);

        // The keys are folded, so the labels come from what the keys are of.
        let items = globals.into_iter().map(|(rank, key, global)| {
            let name = match global {
                Global::Script(file_id, x) => &x.lookup(&self.db[file_id].script_db).name,
                Global::Command(x) if x.decl.name.eq_ignore_ascii_case(key) => &x.decl.name,
                Global::Command(x) => self.db.aliases.get(key).unwrap_or(&x.decl.name),
                Global::Form(x) => &x.name,
                Global::Unknown(x) => x,
            };
            let preselect = (Some(rank) == best).then_some(true);
            CompletionItem { preselect, ..self.item(name.into(), global, rank) }
        });

        (items.collect(), is_incomplete)
    }

    fn item(&self, label: String, global: Global<'_>, rank: Rank) -> CompletionItem {
        let (ty, alias_of, from) = match global {
            Global::Script(file_id, x) => return self.declared(label, file_id, x, rank),
            Global::Command(x) => {
                let name = &x.decl.name;
                let alias_of = (label != *name).then(|| format!("Alias of: {name}\n"));
                (x.decl.ty(), alias_of, self.db[x.source].name.as_str())
            }
            Global::Form(x) => (x.ty.clone(), None, self.db[x.source].name.as_str()),
            Global::Unknown(x) => (self.unknown_ty(x), None, UNDECLARED),
        };
        let alias_of = alias_of.unwrap_or_default();
        let detail = format!("{}\n\n{alias_of}From: {from}", ty.to_string_with_name(&label));

        CompletionItem {
            kind: Some(if ty.as_func().is_some() {
                CompletionItemKind::Function
            } else if ty.is_form() {
                CompletionItemKind::Constant
            } else {
                CompletionItemKind::Variable
            }),
            detail: Some(detail),
            sort_text: Some(sort_text(rank, &label)),
            label,
            ..Default::default()
        }
    }

    /// The item of a name that a file declares: a variable, or the script.
    fn declared(&self, label: String, file_id: FileId, name: NameId, rank: Rank) -> CompletionItem {
        let ty = name.type_(&self.db.doc(file_id));
        let is_variable = self.db[file_id].hir.name != Some(name);

        CompletionItem {
            kind: Some(if ty.as_func().is_some() {
                CompletionItemKind::Function
            // A variable isn't a form, even when it holds one.
            } else if ty.is_form() && !is_variable {
                CompletionItemKind::Constant
            } else {
                CompletionItemKind::Variable
            }),
            detail: Some(ty.to_string_with_name(&label)),
            sort_text: Some(sort_text(rank, &label)),
            label,
            ..Default::default()
        }
    }

    /// The rank of a global name among what a reference is called with, if
    /// it is a command. The commands that need a reference come first, with
    /// the names that nothing declares and something calls.
    fn command_rank(&self, global: &Global<'_>) -> Option<Rank> {
        match global {
            Global::Command(x) if x.decl.receiver.is_some() => Some(Rank::Likely),
            Global::Command(_) => Some(Rank::Rest),
            Global::Unknown(x) => self.unknown_ty(x).as_func().is_some().then_some(Rank::Likely),
            Global::Script(..) | Global::Form(_) => None,
        }
    }

    fn is_plugin_form(&self, global: &Global<'_>) -> bool {
        matches!(global, Global::Form(x) if self.db[x.source].is_plugin)
    }

    /// The type that the uses of a name that nothing declares say it has.
    fn unknown_ty(&self, name: &str) -> Ty {
        self.db.solution.resolve(&Ty::Any, Some(&TyVar::global(name))).ty
    }
}

/// Where a name that nothing declares is said to be from.
const UNDECLARED: &str = "Scriptrunner";

/// Whether a token is a word, which is what a name is while it is typed.
fn is_word(kind: TokenKind) -> bool {
    matches!(kind, TokenKind::IDENT | TokenKind::BOOL | TokenKind::NULL)
        || kind.is_keyword()
        || kind.is_type()
}

/// What a client sorts a name by: its rank, then the name without case, as
/// the global names are cut.
fn sort_text(rank: Rank, label: &str) -> String {
    format!("{}{}", rank as u8, fold_name(label))
}

#[cfg(test)]
mod test {
    use std::collections::HashSet;

    use tower_lsp_server::gen_lsp_types::{
        CompletionItem, CompletionItemKind, CompletionList, CompletionResponse, Position,
        TextDocumentItem, Uri,
    };

    use super::MAX_GLOBALS;
    use crate::{
        db::{Database, FileId},
        features::test::open_files,
        game_data::FormType,
        hir::{
            decl::{DeclSource, FnDecl, Overload, TyPat},
            ty::Ty,
        },
    };

    fn add_doc(db: &mut Database, name: &str, text: &str) -> FileId {
        db.add_doc(TextDocumentItem {
            uri: Uri::parse(&format!("file://{name}")).unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        })
    }

    #[test]
    fn global_names_complete_as_they_are_spelled() {
        let mut db = Database::new();
        let text = "name a; fn () { MyGlobal = 1; My; }";
        let file_id = add_doc(&mut db, "a", text);
        add_doc(&mut db, "b", "name MyScript; fn () {}");
        for _ in db.analyze_workspace() {}

        let character = text.find("My;").unwrap() as u32 + 2;
        let completion = db.doc(file_id).completion(Position { line: 0, character });
        let Some(CompletionResponse::CompletionList(list)) = completion else {
            panic!("no completion")
        };
        let labels = list.items.iter().map(|x| x.label.as_str()).collect::<Vec<_>>();
        assert!(labels.contains(&"MyGlobal"), "{labels:?}");
        assert!(labels.contains(&"MyScript"), "{labels:?}");
    }

    #[test]
    fn names_complete_in_the_scope_that_declares_them() {
        let mut db = Database::new();
        let text = "name a; fn () { fn foo(int MyParam) { My; }; for (int MyIndex = 0;;) { My; } }";
        let file_id = add_doc(&mut db, "a", text);
        for _ in db.analyze_workspace() {}

        let labels = |nth: usize| {
            let character = text.match_indices("My;").nth(nth).unwrap().0 as u32 + 2;
            let completion = db.doc(file_id).completion(Position { line: 0, character });
            let Some(CompletionResponse::CompletionList(list)) = completion else {
                panic!("no completion")
            };
            list.items.into_iter().map(|x| x.label).collect::<Vec<_>>()
        };
        let has = |labels: &[String], name: &str| labels.iter().any(|x| x == name);

        let in_fn = labels(0);
        assert!(has(&in_fn, "MyParam") && has(&in_fn, "foo"), "{in_fn:?}");
        assert!(!has(&in_fn, "MyIndex"), "{in_fn:?}");

        let in_loop = labels(1);
        assert!(has(&in_loop, "MyIndex") && has(&in_loop, "foo"), "{in_loop:?}");
        assert!(!has(&in_loop, "MyParam"), "{in_loop:?}");
    }

    #[test]
    fn names_outside_ascii_complete() {
        let mut db = Database::new();
        let text = "name a; fn () { Привет = 1; Other = 2; При; }";
        let file_id = add_doc(&mut db, "a", text);
        for _ in db.analyze_workspace() {}

        let typed = &text[..text.find("При;").unwrap() + "При".len()];
        let character = typed.encode_utf16().count() as u32;
        let completion = db.doc(file_id).completion(Position { line: 0, character });
        let Some(CompletionResponse::CompletionList(list)) = completion else {
            panic!("no completion")
        };
        let labels = list.items.iter().map(|x| x.label.as_str()).collect::<Vec<_>>();
        assert!(labels.contains(&"Привет"), "{labels:?}");
        assert!(!labels.contains(&"Other"), "{labels:?}");
    }

    /// What completes at the marker of the first of the files of a workspace
    /// that knows the commands, and what it is set up to know besides.
    fn completion(files: &[&str], set_up: impl FnOnce(&mut Database)) -> Option<CompletionList> {
        let mut db = Database::new();
        db.load_functions();
        set_up(&mut db);
        let (file_id, pos) = open_files(&mut db, files);

        match db.doc(file_id).completion(pos)? {
            CompletionResponse::CompletionList(list) => Some(list),
            CompletionResponse::CompletionItemList(_) => panic!("not a list"),
        }
    }

    fn add_forms(db: &mut Database, forms: &[String]) {
        let source = db.add_source("Test.esm", true);
        for form in forms {
            db.add_form(source, form.clone(), Ty::form(FormType::ACHR));
        }
    }

    /// A command, which needs a reference to be called on or doesn't.
    fn command(name: &str, needs_ref: bool) -> FnDecl {
        FnDecl {
            name: name.into(),
            overloads: vec![Overload { params: vec![], ret: TyPat::Ty(Ty::Any) }],
            source: DeclSource::Override,
            receiver: needs_ref.then(Ty::ref_),
            callee: None,
            guard: None,
        }
    }

    /// The labels that complete in a workspace that knows some forms, and
    /// whether there are more of them.
    fn complete_in(files: &[&str], forms: &[String]) -> Option<(Vec<String>, bool)> {
        let list = completion(files, |db| add_forms(db, forms))?;
        Some((list.items.into_iter().map(|x| x.label).collect(), list.is_incomplete))
    }

    /// What completes at the marker in the statements of a function.
    fn items(stmts: &str) -> CompletionList {
        let text = format!("name a; fn () {{ {stmts} }}");
        completion(&[&text], |_| ()).expect(stmts)
    }

    fn item<'a>(list: &'a CompletionList, label: &str) -> &'a CompletionItem {
        let mut items = list.items.iter().filter(|x| x.label == label);
        let item = items.next().unwrap_or_else(|| panic!("no `{label}`"));
        assert!(items.next().is_none(), "`{label}` completes twice");
        item
    }

    /// The labels that complete at the marker in the statements of a
    /// function.
    fn complete(stmts: &str) -> Option<Vec<String>> {
        let text = format!("name a; fn () {{ {stmts} }}");
        complete_in(&[&text], &[]).map(|x| x.0)
    }

    fn has(labels: &[String], name: &str) -> bool {
        labels.iter().any(|x| x == name)
    }

    #[test]
    fn names_complete_wherever_they_are_typed() {
        for stmts in [
            "foo(GetSe§);",
            "foo(1, GetSe§);",
            "foo(GetSe§",
            "x = GetSe§;",
            "x = 1 + GetSe§;",
            "x = [1, GetSe§];",
            "x = \"a ${GetSe§}\";",
            "if (GetSe§) {}",
            "return GetSe§;",
            "GetSe§",
        ] {
            let labels = complete(&format!("int local; {stmts}")).expect(stmts);
            assert!(has(&labels, "local") && has(&labels, "GetSelf"), "{stmts}: {labels:?}");
            assert!(!has(&labels, "GetItemCount"), "{stmts}: {labels:?}");
        }

        // With nothing typed of the name yet.
        for stmts in ["foo(§);", "foo(1, §);", "x = §;", "x = 1 + §;", "§"] {
            let labels = complete(&format!("int local; {stmts}")).expect(stmts);
            assert!(has(&labels, "local") && labels.len() > MAX_GLOBALS, "{stmts}: {labels:?}");
        }
    }

    #[test]
    fn a_keyword_is_the_start_of_a_name() {
        let labels = complete("Ref§").unwrap();
        assert!(has(&labels, "RefAddr") && !has(&labels, "GetSelf"), "{labels:?}");
    }

    #[test]
    fn nothing_completes_in_text() {
        for stmts in ["// Ge§", "/* Ge§ */", "x = \"Ge§\";", "x = 12§;", "x = 1.§;", "x = 1.§5;"]
        {
            assert_eq!(complete(stmts), None, "{stmts}");
        }
        // A name that starts with a digit is no number that is being typed.
        for stmts in ["x = 3D.§;", "x = 0x1F.§;", "x = 3dNpc.§;"] {
            assert!(complete(stmts).is_some(), "{stmts}");
        }
    }

    #[test]
    fn a_dot_is_followed_by_commands() {
        let script = "name GetSelfHelper; fn () {}";
        let forms = ["GetSelfMarker".to_string()];
        let labels = |stmts: &str| {
            let text = format!("name a; fn () {{ int GetSelfCount; {stmts} }}");
            complete_in(&[&text, script], &forms).unwrap().0
        };

        for stmts in ["player.GetSe§;", "player.GetSe§", "player . GetSe§;", "foo(player.GetSe§);"]
        {
            let labels = labels(stmts);
            assert!(has(&labels, "GetSelf"), "{stmts}: {labels:?}");
            // A variable, a script and a form aren't called on a reference.
            for name in ["GetSelfCount", "GetSelfHelper", "GetSelfMarker"] {
                assert!(!has(&labels, name), "{stmts}: {labels:?}");
            }
        }
        // They are named anywhere else.
        let elsewhere = labels("GetSe§;");
        for name in ["GetSelf", "GetSelfCount", "GetSelfHelper", "GetSelfMarker"] {
            assert!(has(&elsewhere, name), "{elsewhere:?}");
        }

        // With nothing typed of the name yet.
        for stmts in ["player.§;", "player.§", "player. §;", "foo(player.§);"] {
            let labels = labels(stmts);
            assert!(labels.len() == MAX_GLOBALS && !has(&labels, "GetSelfCount"), "{stmts}");
        }
    }

    #[test]
    fn a_command_is_called_on_a_reference_whatever_else_has_its_name() {
        let script = "name GetSelf; fn () {}";
        let text = "name a; fn () { player.GetSel§; GetSel§; }";
        let list = completion(&[text, script], |_| ()).unwrap();
        assert_eq!(item(&list, "GetSelf").kind, Some(CompletionItemKind::Function));
        let detail = item(&list, "GetSelf").detail.as_deref().unwrap();
        assert!(detail.ends_with("From: Base game"), "{detail}");
    }

    #[test]
    fn a_name_is_what_it_is_called_as_where_it_is_typed() {
        // A script is called by its name, like the command that has it.
        let script = "name GetSelf; fn (int x) {}";
        let list = completion(&["name a; fn () { GetSel§; }", script], |_| ()).unwrap();
        let detail = item(&list, "GetSelf").detail.as_deref().unwrap();
        assert_eq!(detail, "fn GetSelf(number) -> any");

        // A command is called by a name that a form has, too.
        let forms = ["GetSelf".to_string()];
        let list = completion(&["name a; fn () { GetSel§; }"], |db| add_forms(db, &forms));
        let list = list.unwrap();
        assert_eq!(item(&list, "GetSelf").kind, Some(CompletionItemKind::Function));
    }

    #[test]
    fn a_command_is_from_what_has_it() {
        let list = items("TypeO§;");
        let detail = item(&list, "TypeOf").detail.as_deref().unwrap();
        // An override is of a command, which is still xNVSE's.
        assert!(detail.ends_with("From: NVSE"), "{detail}");

        let list = items("MyGlobal = 1; MyG§;");
        let detail = item(&list, "MyGlobal").detail.as_deref().unwrap();
        assert!(detail.ends_with("From: Scriptrunner"), "{detail}");
    }

    #[test]
    fn a_dot_is_followed_by_names_that_are_called() {
        let labels = complete("MyCommand(1); MyValue = 1; player.My§;").unwrap();
        assert_eq!(labels, ["MyCommand"]);
    }

    #[test]
    fn a_dot_is_followed_by_the_fields_that_are_used() {
        let labels = complete("int local; q.count = 1; r.other = 1; q.§;").unwrap();
        assert!(has(&labels, "count"), "{labels:?}");
        assert!(!has(&labels, "other") && !has(&labels, "local"), "{labels:?}");

        // The field that is being typed isn't one to complete it with.
        let labels = complete("q.count = 1; q.cou§;").unwrap();
        assert!(has(&labels, "count") && !has(&labels, "cou"), "{labels:?}");
    }

    #[test]
    fn fields_are_known_of_what_has_no_type_variable() {
        // A form is what it is declared to be, whatever its uses say.
        let text = "name a; fn () { SomeQuest.stage = 1; SomeQuest.§; }";
        let labels = complete_in(&[text], &["SomeQuest".to_string()]).unwrap().0;
        assert!(has(&labels, "stage"), "{labels:?}");

        // As is a variable where a guard narrows it.
        let labels = complete("ref q; q.count = 1; if (IsReference(q)) { q.§; }").unwrap();
        assert!(has(&labels, "count"), "{labels:?}");
    }

    #[test]
    fn names_complete_at_the_end_of_an_unfinished_script() {
        for end in ["", "x = ", "foo(1, ", "if (c) { int inner; } ", "for (int inner in a) { } "] {
            let text = format!("name a; fn () {{ int local; {end}§");
            let labels = complete_in(&[&text], &[]).expect(end).0;
            assert!(has(&labels, "local") && !has(&labels, "inner"), "{end}: {labels:?}");
        }
    }

    #[test]
    fn names_of_a_closed_scope_do_not_complete() {
        for stmts in [
            "{ int inner; } §",
            "if (c) { int inner; } §",
            "for (int inner = 0;;) { } §",
            "for ([int inner, _] in a) { } §",
            "match (v) { int inner -> { } } §",
            "fn f(int inner) { } §",
            "ref g = fn (int inner) { } §;",
        ] {
            let labels = complete(&format!("int local; {stmts}")).expect(stmts);
            assert!(has(&labels, "local") && !has(&labels, "inner"), "{stmts}: {labels:?}");
        }
        // A map isn't a block.
        let labels = complete("ref g = fn (int inner) -> {1::inner} §;").unwrap();
        assert!(has(&labels, "inner"), "{labels:?}");
    }

    #[test]
    fn a_name_that_is_being_typed_is_not_a_global() {
        let labels = complete("MyGlobal = 1; MyGl§;").unwrap();
        assert_eq!(labels, ["MyGlobal"]);
    }

    #[test]
    fn the_globals_of_a_response_are_capped() {
        let forms = (0..MAX_GLOBALS + 5).map(|x| format!("Zed{x:04}")).collect::<Vec<_>>();
        let script = "name ZedScript; fn () {}";
        let complete = |stmts: &str| {
            let text = format!("name a; fn () {{ int local; ZedUnknown = 1; {stmts} }}");
            complete_in(&[&text, script], &forms).unwrap()
        };

        let (labels, is_incomplete) = complete("Zed§;");
        assert!(is_incomplete);
        // The variables in scope are all there, whatever is typed.
        assert!(has(&labels, "local"), "{labels:?}");
        assert_eq!(labels.len(), 1 + MAX_GLOBALS);
        // The forms of plugins come after everything else, in the order of
        // their names.
        assert!(has(&labels, "ZedScript") && has(&labels, "ZedUnknown"), "{labels:?}");
        assert!(has(&labels, "Zed0000") && has(&labels, &forms[MAX_GLOBALS - 3]), "{labels:?}");
        assert!(!has(&labels, &forms[MAX_GLOBALS - 2]), "{labels:?}");

        let (labels, is_incomplete) = complete("Zed000§;");
        assert!(!is_incomplete);
        assert_eq!(labels.len(), 1 + 10, "{labels:?}");
    }

    #[test]
    fn a_field_completes_as_it_is_spelled() {
        let labels = complete("q.iStage = 1; q.ISTAGE = 2; q.§;").unwrap();
        assert!(has(&labels, "iStage"), "{labels:?}");
        assert!(!has(&labels, "istage") && !has(&labels, "ISTAGE"), "{labels:?}");

        // Whatever the case of what is typed of it.
        let labels = complete("q.iStage = 1; q.IST§;").unwrap();
        assert!(has(&labels, "iStage") && !has(&labels, "IST"), "{labels:?}");
    }

    #[test]
    fn an_alias_completes_as_it_is_spelled() {
        let list = items("GetA§;");
        let alias = item(&list, "GetAV");
        let detail = alias.detail.as_deref().unwrap();
        assert!(detail.starts_with("fn GetAV("), "{detail}");
        assert!(detail.contains("Alias of: GetActorValue\n"), "{detail}");

        let command = item(&list, "GetActorValue");
        assert!(!command.detail.as_deref().unwrap().contains("Alias of"));

        // A command and its alias are two names, not the same one twice.
        let labels = list.items.iter().map(|x| &x.label).collect::<HashSet<_>>();
        assert_eq!(labels.len(), list.items.len());
    }

    #[test]
    fn a_variable_is_one_whatever_it_holds() {
        let text = "name a; fn () { ref MyRef; int MyInt; fn MyFn() {}; MyUnknown = 1; My§; }";
        let scripts = ["name MyScript;", "name MyCallable; fn () {}"];
        let forms = ["MyForm".to_string()];
        let list = completion(&[text, scripts[0], scripts[1]], |db| add_forms(db, &forms)).unwrap();

        for (label, kind) in [
            ("MyRef", CompletionItemKind::Variable),
            ("MyInt", CompletionItemKind::Variable),
            ("MyUnknown", CompletionItemKind::Variable),
            ("MyFn", CompletionItemKind::Function),
            ("MyCallable", CompletionItemKind::Function),
            ("MyScript", CompletionItemKind::Constant),
            ("MyForm", CompletionItemKind::Constant),
        ] {
            assert_eq!(item(&list, label).kind, Some(kind), "{label}");
        }
    }

    #[test]
    fn names_are_sorted_by_where_they_are_from() {
        let text = "name a; fn () { int ZedLocal; ZedUnknown = 1; Zed§; }";
        let script = "name ZedScript; fn () {}";
        let list = completion(&[text, script], |db| {
            add_forms(db, &["ZedForm".to_string()]);
            let gdb = db.add_source("Test", false);
            db.add_test_fn(gdb, command("ZedCommand", false));
        });
        let list = list.unwrap();

        for (label, sort_text) in [
            ("ZedLocal", "0zedlocal"),
            ("ZedCommand", "1zedcommand"),
            ("ZedScript", "1zedscript"),
            ("ZedUnknown", "1zedunknown"),
            ("ZedForm", "2zedform"),
        ] {
            assert_eq!(item(&list, label).sort_text.as_deref(), Some(sort_text));
        }
    }

    #[test]
    fn commands_that_need_a_reference_come_first_after_a_dot() {
        let text = "name a; fn () { q.zedField = 1; ZedCalled(1); q.Zed§; }";
        let list = completion(&[text], |db| {
            let gdb = db.add_source("Test", false);
            for i in 0..MAX_GLOBALS + 5 {
                db.add_test_fn(gdb, command(&format!("Zed{i:04}"), false));
            }
            db.add_test_fn(gdb, command("ZedOnRef", true));
        });
        let list = list.unwrap();

        for (label, sort_text) in [
            ("zedField", "0zedfield"),
            // A name that nothing declares is called for a reason.
            ("ZedCalled", "1zedcalled"),
            ("ZedOnRef", "1zedonref"),
            ("Zed0000", "2zed0000"),
        ] {
            assert_eq!(item(&list, label).sort_text.as_deref(), Some(sort_text));
        }

        // The cut is in the same order.
        assert!(list.is_incomplete);
        assert_eq!(list.items.len(), 1 + MAX_GLOBALS);
        let labels = list.items.iter().map(|x| x.label.clone()).collect::<Vec<_>>();
        assert!(has(&labels, &format!("Zed{:04}", MAX_GLOBALS - 3)), "{labels:?}");
        assert!(!has(&labels, &format!("Zed{:04}", MAX_GLOBALS - 2)), "{labels:?}");
    }

    /// The labels of what a client is to select one of.
    fn selected(list: &CompletionList) -> Vec<&str> {
        let selected = list.items.iter().filter(|x| x.preselect == Some(true));
        selected.map(|x| x.label.as_str()).collect()
    }

    #[test]
    fn a_client_selects_from_the_best_rank_after_a_dot() {
        let complete = |stmts: &str| {
            let text = format!("name a; fn () {{ int Zed; q.zedField = 1; q.other = 1; {stmts} }}");
            let list = completion(&[&text], |db| {
                let gdb = db.add_source("Test", false);
                db.add_test_fn(gdb, command("ZedOnRef", true));
                db.add_test_fn(gdb, command("ZedOnRefToo", true));
                db.add_test_fn(gdb, command("ZedFree", false));
            });
            list.unwrap()
        };

        // The fields, if any are known.
        assert_eq!(selected(&complete("q.§;")), ["other", "zedField"]);
        assert_eq!(selected(&complete("q.Zed§;")), ["zedField"]);
        // Then the commands that need a reference, without a field that
        // starts with what is typed.
        assert_eq!(selected(&complete("q.ZedO§;")), ["ZedOnRef", "ZedOnRefToo"]);
        assert_eq!(selected(&complete("player.Zed§;")), ["ZedOnRef", "ZedOnRefToo"]);
        // Then the other commands.
        assert_eq!(selected(&complete("player.ZedF§;")), ["ZedFree"]);

        // Anywhere else a name is typed without one that is selected, so
        // that ending the line doesn't complete it.
        assert_eq!(selected(&complete("Zed§;")), [] as [&str; 0]);
        assert_eq!(selected(&complete("§;")), [] as [&str; 0]);

        // A client asks again as the name after a `.` is typed, or it would
        // filter the names it has, and keep what was selected from before
        // the field stopped being what is typed.
        for stmts in ["q.z§;", "q.ZedO§;", "player.ZedF§;"] {
            assert!(complete(stmts).is_incomplete, "{stmts}");
        }
        assert!(!complete("Zed§;").is_incomplete);
    }
}
