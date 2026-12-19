use std::{iter, sync::LazyLock};

use itertools::Itertools;
use tower_lsp_server::gen_lsp_types::{
    CompletionItem, CompletionItemKind, CompletionList, CompletionResponse, InsertTextFormat,
    Position,
};

use crate::{
    ast::{self, AstNode},
    db::{FileId, Global, Lookup, NameId, NamePos, fold_name},
    doc::Doc,
    hir::{
        constraint::TyVar,
        ty::{Symbol, Ty},
    },
    lexer::Lexer,
    parser::{Input, takes_last},
    syntax_node::{BLOCK_TYPES, BlockParam, NodeKind, Token, TokenKind},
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
    /// A word of the language, or a snippet of one.
    Keyword,
    /// A global name that is likely to be meant where the name is typed.
    Likely,
    /// The other global names.
    Rest,
}

/// A word of the language, or a snippet that starts with one. It completes
/// where the parser takes its tokens.
#[derive(Debug)]
struct Keyword {
    label: String,
    /// The text of a snippet, which a word has none of.
    snippet: Option<String>,
    /// The word, or the snippet before anything is typed into it.
    text: String,
    /// The tokens of that text on its own.
    kinds: Vec<TokenKind>,
}

impl Keyword {
    fn new(label: String, snippet: Option<String>) -> Self {
        let text = snippet.as_deref().map_or_else(|| label.clone(), expanded);
        let kinds = kinds(Lexer::new(&text)).expect("a keyword that the lexer has an error for");
        Self { label, snippet, text, kinds }
    }
}

/// The snippets of the statements and of the functions, each with its label.
/// A tab stop has a placeholder wherever the parser wants something.
const SNIPPETS: [(&str, &str); 11] = [
    ("if (..) {..}", "if (${1:condition}) {\n\t$0\n}"),
    ("else {..}", "else {\n\t$0\n}"),
    ("else if (..) {..}", "else if (${1:condition}) {\n\t$0\n}"),
    ("while (..) {..}", "while (${1:condition}) {\n\t$0\n}"),
    ("for (..; ..; ..) {..}", "for (int ${1:i} = ${2:0}; $1 < ${3:count}; $1++) {\n\t$0\n}"),
    ("for ([..] in ..) {..}", "for ([${1:int} ${2:value}] in ${3:values}) {\n\t$0\n}"),
    (
        "for ([.., ..] in ..) {..}",
        "for ([${1:int} ${2:key}, ${3:int} ${4:value}] in ${5:values}) {\n\t$0\n}",
    ),
    ("match (..) {..}", "match (${1:value}) {\n\t${2:1} -> {\n\t\t$0\n\t}\n}"),
    ("fn name(..) {..}", "fn ${1:func}($2) {\n\t$0\n};"),
    ("fn (..) {..}", "fn ($1) {\n\t$0\n}"),
    ("fn (..) -> ..", "fn ($1) -> ${2:value}"),
];

static KEYWORDS: LazyLock<Vec<Keyword>> = LazyLock::new(|| {
    let word = |x: &str| Keyword::new(x.into(), None);
    let snippet = |label: String, text: String| Keyword::new(label, Some(text));

    // `not` is half of an operator, and `true` and `false` are one kind of
    // token.
    let fixed = TokenKind::FIXED.iter().filter(|x| is_word(x.1) && x.1 != TokenKind::NOT_KW);
    let words = fixed.map(|x| x.0).chain(["not in", "true", "false"]);
    // As its name says, no script has a use for `Unused2`.
    let blocks = BLOCK_TYPES.iter().filter(|x| x.0 != "Unused2");

    let mut keywords = words.map(word).collect_vec();
    keywords.extend(SNIPPETS.iter().map(|x| snippet(x.0.into(), x.1.into())));
    for (name, param) in blocks {
        keywords.push(word(name));
        // The parameter that a block can't do without is in its snippet.
        keywords.push(match param {
            BlockParam::Form { required: true } => {
                snippet(format!("{name}::.. {{..}}"), format!("{name}::${{1:form}} {{\n\t$0\n}}"))
            }
            _ => snippet(format!("{name} {{..}}"), format!("{name} {{\n\t$0\n}}")),
        });
    }
    keywords
});

/// The tokens that the parser reads of what a lexer has left, unless the
/// lexer has an error for any of it.
fn kinds(mut lexer: Lexer<'_>) -> Option<Vec<TokenKind>> {
    let is_read =
        |x: &TokenKind| !matches!(x, TokenKind::WHITESPACE | TokenKind::COMMENT | TokenKind::EOF);
    let kinds = lexer.by_ref().map(|x| x.kind).filter(is_read).collect();
    lexer.into_errors().is_empty().then_some(kinds)
}

/// The text of a snippet before anything is typed into it, which has the
/// placeholder of each tab stop where the tab stop is.
fn expanded(snippet: &str) -> String {
    let mut text = String::new();
    // The placeholders so far, each with the number of its tab stop.
    let mut placeholders: Vec<(&str, &str)> = vec![];
    let mut rest = snippet;

    while let Some((before, stop)) = rest.split_once('$') {
        text.push_str(before);
        if let Some(stop) = stop.strip_prefix('{') {
            // `${1:placeholder}`.
            let (stop, after) = stop.split_once('}').expect("a tab stop has no '}'");
            let (number, placeholder) = stop.split_once(':').expect("a tab stop has no ':'");
            placeholders.push((number, placeholder));
            text.push_str(placeholder);
            rest = after;
        } else {
            // `$1`, which is where the placeholder of its tab stop is too,
            // if that has one.
            let len = stop.bytes().take_while(u8::is_ascii_digit).count();
            let (number, after) = stop.split_at(len);
            text.push_str(placeholders.iter().find(|x| x.0 == number).map_or("", |x| x.1));
            rest = after;
        }
    }
    text.push_str(rest);
    text
}

impl Doc<'_> {
    /// What completes at a position, for a client that has snippets or
    /// doesn't.
    pub fn completion(&self, pos: Position, snippets: bool) -> Option<CompletionResponse> {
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
                let (commands, _) = self.globals(&prefix, NamePos::Method, &[], rank, no_field);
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
                // A word goes after what is before it, whatever is typed of
                // it so far.
                let start = word_token.map_or(offset, |x| x.offset) as usize;
                let before =
                    self.text.char_indices().nth(start).map_or(&*self.text, |x| &self.text[..x.0]);
                let keywords = keywords(before, &prefix, snippets);
                // A name is typed before the arguments that make a call of
                // it, so that it is what it would be with them.
                let globals = self.globals(&prefix, NamePos::Callee, &keywords, rank, false);

                let mut items = self.locals(word_token.or(prev));
                items.extend(keywords);
                (items, globals)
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
    /// position, and none is a keyword that completes there. The ones of the
    /// best rank there is can be for the client to select one of.
    fn globals(
        &self,
        prefix: &str,
        pos: NamePos,
        keywords: &[CompletionItem],
        rank: impl Fn(&Global<'_>) -> Option<Rank>,
        select_best: bool,
    ) -> (Vec<CompletionItem>, bool) {
        let globals = self.db.globals(prefix, pos).filter(|(key, global)| {
            // A name that nothing declares is only known by its uses, and
            // the one that is being typed is a use.
            !(*key == prefix && matches!(global, Global::Unknown(_)))
        });
        // A word that is a keyword where it is typed is no name there,
        // whatever has it: NVSE's `while` is a command, and so is the game's
        // `MenuMode`, which is a name wherever it is no block type.
        let is_name = |key: &str| match TokenKind::from_str(key) {
            Some(x) if x.is_contextual() => {
                !keywords.iter().any(|x| x.label.eq_ignore_ascii_case(key))
            }
            Some(_) => false,
            None => true,
        };
        let globals = globals.filter(|(key, _)| is_name(key));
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

/// The words of the language that start with what is typed and go after a
/// text, and the snippets of them for a client that has snippets. The lexer
/// and the parser say which go there: each is asked about a word with the
/// text before it.
fn keywords(before: &str, typed: &str, snippets: bool) -> Vec<CompletionItem> {
    let mut lexer = Lexer::new(before);
    let mut tokens = lexer.by_ref().map(|x| x.kind).collect_vec();
    // The end of the text, which is where the word goes.
    tokens.pop();
    let len = tokens.len();

    // What the parser said of the tokens that it was asked about. Many words
    // are the same tokens to it.
    let mut asked: Vec<(&[TokenKind], bool)> = vec![];
    let mut fits = |kinds: &'static [TokenKind]| {
        if let Some((_, fits)) = asked.iter().find(|x| x.0 == kinds) {
            return *fits;
        }
        tokens.extend_from_slice(kinds);
        let input = Input::new(tokens.iter().copied(), lexer.string_ends());
        tokens.truncate(len);

        let fits = takes_last(input, kinds.len());
        asked.push((kinds, fits));
        fits
    };

    let keywords = KEYWORDS.iter().filter(|x| snippets || x.snippet.is_none());
    let started = keywords.filter(|x| fold_name(&x.label).starts_with(typed));
    // In a string a word is text, and in an interpolation the lexer has an
    // error for a `{` and for the end of a line.
    let lexed = started.filter(|x| kinds(lexer.followed_by(&x.text)).as_ref() == Some(&x.kinds));
    let items = lexed.filter(|x| fits(&x.kinds)).map(|x| CompletionItem {
        kind: Some(match x.snippet {
            Some(_) => CompletionItemKind::Snippet,
            None => CompletionItemKind::Keyword,
        }),
        sort_text: Some(sort_text(Rank::Keyword, &x.label)),
        insert_text_format: x.snippet.as_ref().map(|_| InsertTextFormat::Snippet),
        insert_text: x.snippet.clone(),
        label: x.label.clone(),
        ..Default::default()
    });
    items.collect()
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

    use itertools::Itertools;
    use tower_lsp_server::gen_lsp_types::{
        CompletionItem, CompletionItemKind, CompletionList, CompletionResponse, InsertTextFormat,
        Position, TextDocumentItem, Uri,
    };

    use super::{KEYWORDS, MAX_GLOBALS, expanded};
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
        let completion = db.doc(file_id).completion(Position { line: 0, character }, true);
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
            let completion = db.doc(file_id).completion(Position { line: 0, character }, true);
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
        let completion = db.doc(file_id).completion(Position { line: 0, character }, true);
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

        match db.doc(file_id).completion(pos, true)? {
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
            ("ZedCommand", "2zedcommand"),
            ("ZedScript", "2zedscript"),
            ("ZedUnknown", "2zedunknown"),
            ("ZedForm", "3zedform"),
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
            ("ZedCalled", "2zedcalled"),
            ("ZedOnRef", "2zedonref"),
            ("Zed0000", "3zed0000"),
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

    /// The words and the snippets that complete at the marker of a script,
    /// in the order of their labels.
    fn keywords(text: &str) -> Vec<String> {
        let list = completion(&[text], |_| ()).unwrap_or_else(|| panic!("{text}"));
        let is_keyword = |x: &CompletionItem| {
            matches!(x.kind, Some(CompletionItemKind::Keyword | CompletionItemKind::Snippet))
        };
        list.items.into_iter().filter(is_keyword).map(|x| x.label).sorted().collect()
    }

    /// The same at the marker in the statements of a function.
    fn keywords_in(stmts: &str) -> Vec<String> {
        keywords(&format!("name a; fn () {{ {stmts} }}"))
    }

    const TYPES: [&str; 7] = ["array", "bool", "double", "float", "int", "ref", "string"];

    #[test]
    fn a_statement_starts_with_its_keywords() {
        for stmts in [
            "§",
            "x = 1; §",
            "{ §",
            "while (c) { § }",
            "if (c) {} else {} §",
            "for (int i in a) {} §",
            "match (v) { 1 -> {} } §",
            "fn f() {}; §",
        ] {
            let words = keywords_in(stmts);
            let starts = ["if", "while", "for", "match", "return", "break", "continue", "fn"];
            for word in starts.into_iter().chain(TYPES) {
                assert!(has(&words, word), "{stmts}: {words:?}");
            }
            // What goes on with something doesn't start a statement, and
            // neither does what is a name in one.
            for word in ["else", "in", "not in", "name", "version", "GameMode"] {
                assert!(!has(&words, word), "{stmts}: {words:?}");
            }
        }
        // A block is a function to its statements.
        assert_eq!(keywords("name a; GameMode { § }"), keywords_in("§"));
    }

    #[test]
    fn an_expression_starts_with_a_value() {
        for stmts in [
            "x = §",
            "x = y + §",
            "x = !§",
            "x = c ? 1 : §",
            "x = [§",
            "int x = §",
            "foo(§",
            "foo(1, §",
            "return §",
            "if (§",
            "for (int i = 0; §",
            "ref f = fn () -> §",
            "match (v) { §",
        ] {
            let values = ["false", "fn", "fn (..) -> ..", "fn (..) {..}", "null", "true"];
            assert_eq!(keywords_in(stmts), values, "{stmts}");
        }
    }

    #[test]
    fn a_string_takes_what_the_lexer_reads_in_it() {
        // An interpolation ends at the next `}` and its string with the
        // line, so a snippet with a block in it doesn't go there.
        let values = ["false", "fn", "fn (..) -> ..", "null", "true"];
        for stmts in ["x = \"a ${§}\";", "x = \"a ${§", "x = \"${1 + §}\";"] {
            assert_eq!(keywords_in(stmts), values, "{stmts}");
        }
        // And a word in the text of a string is text.
        for stmts in ["x = \"§\";", "x = \"§", "x = \"${y}§\";"] {
            assert_eq!(keywords_in(stmts), [""; 0], "{stmts}");
        }
    }

    #[test]
    fn an_operand_is_followed_by_an_operator() {
        for stmts in ["x = y §", "x = 1 §", "x = [1, 2] §", "foo(1 §", "x = (y) §"] {
            assert_eq!(keywords_in(stmts), ["in", "not in"], "{stmts}");
        }
        // The variable of a loop isn't an operand, and `not` is half of an
        // operator.
        for stmts in ["for (int i §", "for ([int k, int v] §", "x = y not §"] {
            assert_eq!(keywords_in(stmts), ["in"], "{stmts}");
        }
    }

    #[test]
    fn else_follows_the_block_of_an_if() {
        for stmts in ["if (c) {} §", "if (c) {} else if (d) {} §"] {
            let words = keywords_in(stmts);
            for word in ["else", "else {..}", "else if (..) {..}", "if", "while"] {
                assert!(has(&words, word), "{stmts}: {words:?}");
            }
        }
        // An `else` goes on with its block, or with another `if`.
        assert_eq!(keywords_in("if (c) {} else §"), ["if", "if (..) {..}"]);

        for stmts in ["if (c) {} else {} §", "while (c) {} §", "if (c) { § }", "if (c) §"] {
            let words = keywords_in(stmts);
            assert!(!words.iter().any(|x| x.starts_with("else")), "{stmts}: {words:?}");
        }
    }

    #[test]
    fn a_script_starts_with_its_name() {
        for text in ["§", "// A header.\n§", "na§"] {
            assert_eq!(keywords(text), ["name"], "{text}");
        }
        assert_eq!(keywords("name a;\n#§"), ["version"]);
    }

    #[test]
    fn a_script_goes_on_with_its_items() {
        for text in ["name a; §", "name a; int x; §", "name a; fn () {} §", "name a; OnLoad {} §"]
        {
            let words = keywords(text);
            let items = ["fn", "fn (..) {..}", "GameMode", "GameMode {..}", "MenuMode", "OnHit"];
            for word in items.into_iter().chain(TYPES) {
                assert!(has(&words, word), "{text}: {words:?}");
            }
            // The parameter that a block can't do without is in its snippet.
            assert!(has(&words, "OnPackageDone::.. {..}"), "{text}: {words:?}");
            assert!(!has(&words, "OnPackageDone {..}"), "{text}: {words:?}");

            // A statement is in a block, and a function with a name is one.
            for word in ["if", "return", "name", "fn name(..) {..}", "fn (..) -> .."] {
                assert!(!has(&words, word), "{text}: {words:?}");
            }
            assert!(!words.iter().any(|x| x.starts_with("Unused2")), "{text}: {words:?}");
        }
    }

    #[test]
    fn a_type_is_where_a_variable_is_declared() {
        let params = ["name a; fn (§", "name a; fn (int a, §"];
        let loops =
            ["for (§", "for ([§", "for ([int k, §"].map(|x| format!("name a; fn () {{ {x}"));
        for text in params.into_iter().chain(loops.iter().map(|x| x.as_str())) {
            assert_eq!(keywords(text), TYPES, "{text}");
        }
    }

    #[test]
    fn no_word_goes_where_only_a_name_does() {
        for stmts in ["int §", "int x, §", "fn §", "for (int §", "player.§", "x = y.§"] {
            assert_eq!(keywords_in(stmts), [""; 0], "{stmts}");
        }
        for text in ["name §", "name a; fn (int §", "name a; OnHit §"] {
            assert_eq!(keywords(text), [""; 0], "{text}");
        }
    }

    #[test]
    fn no_word_goes_where_something_else_is_missing() {
        // A `;`, a block, a `(`, a `->` and what closes a string.
        for stmts in [
            "int x §",
            "fn f() {} §",
            "break §",
            "if (c) §",
            "for (int i = 0; i < 3; i++) §",
            "if §",
            "match (v) { x §",
            "x = \"${y}§\";",
        ] {
            assert_eq!(keywords_in(stmts), [""; 0], "{stmts}");
        }
    }

    #[test]
    fn an_error_before_a_word_is_none_of_the_word() {
        // The statement before the word, and the script itself, which has
        // no name.
        for text in ["name a; fn () { x = (1 + ; §", "fn () { §"] {
            let words = keywords(text);
            assert!(has(&words, "while") && !has(&words, "else"), "{text}: {words:?}");
        }
        // A string that its line ends is an operand that isn't closed, and
        // the parser says so where the word is, before it looks at the word.
        assert_eq!(keywords_in("x = \"abc\n §"), ["in", "not in"]);
        // What the parser skips is no place for a word, and what it goes on
        // with after it is.
        let words = keywords("name a; x = 1; y §");
        assert!(has(&words, "fn") && has(&words, "OnLoad"), "{words:?}");
        assert!(!has(&words, "if") && !has(&words, "in"), "{words:?}");
    }

    #[test]
    fn keywords_start_with_what_is_typed() {
        for stmts in ["wh§", "WH§", "wh§ile", "x = 1; Wh§"] {
            assert_eq!(keywords_in(stmts), ["while", "while (..) {..}"], "{stmts}");
        }
        assert_eq!(keywords_in("x = y n§"), ["not in"]);
        assert_eq!(keywords_in("x = t§"), ["true"]);
        assert_eq!(keywords_in("if (c) {} el§"), ["else", "else if (..) {..}", "else {..}"]);
        assert_eq!(keywords("name a; game§"), ["GameMode", "GameMode {..}"]);

        // A word that is typed in full is still one that completes.
        assert_eq!(keywords_in("x = true§"), ["true"]);
        assert_eq!(keywords_in("for§"), [
            "for",
            "for (..; ..; ..) {..}",
            "for ([.., ..] in ..) {..}",
            "for ([..] in ..) {..}"
        ]);
    }

    #[test]
    fn a_snippet_goes_where_all_of_it_does() {
        // A function has a name in a statement, and none anywhere else.
        let fns = |words: Vec<String>| words.into_iter().filter(|x| x.starts_with("fn ")).collect();
        let fns_in = |text: &str| -> Vec<String> { fns(keywords(text)) };
        assert_eq!(fns_in("name a; fn () { §"), ["fn name(..) {..}"]);
        assert_eq!(fns_in("name a; fn () { x = §"), ["fn (..) -> ..", "fn (..) {..}"]);
        assert_eq!(fns_in("name a; §"), ["fn (..) {..}"]);

        // An `if` after an `else` is one, and the `else` it could have isn't
        // what the `else` goes on with.
        assert_eq!(keywords_in("if (c) {} else §"), ["if", "if (..) {..}"]);
    }

    #[test]
    fn every_keyword_goes_somewhere() {
        let places = [
            "§",
            "name a; §",
            "name a; #§",
            "name a; fn () { §",
            "name a; fn () { if (c) {} §",
            "name a; fn () { x = §",
            "name a; fn () { x = y §",
        ];
        let offered = places.iter().flat_map(|x| keywords(x)).collect::<HashSet<_>>();
        for keyword in KEYWORDS.iter() {
            assert!(offered.contains(&keyword.label), "{}", keyword.label);
        }
        // A word and its snippet are two items, and no two have a label.
        let labels = KEYWORDS.iter().map(|x| &x.label).collect::<HashSet<_>>();
        assert_eq!(labels.len(), KEYWORDS.len());
    }

    #[test]
    fn the_server_has_nothing_against_a_snippet() {
        // Where the snippets go, and what ends the script after each.
        let places = [
            ("name a; ", ""),
            ("name a; fn () { ", " }"),
            ("name a; fn () { if (c) {} ", " }"),
            ("name a; fn () { ref f = ", "; }"),
            ("name a; fn () { x = \"a ${", "}\"; }"),
        ];
        let mut db = Database::new();
        db.load_functions();
        let mut clean = HashSet::new();

        for (before, after) in places {
            let offered = keywords(&format!("{before}§"));
            for keyword in KEYWORDS.iter().filter(|x| has(&offered, &x.label)) {
                let Some(snippet) = &keyword.snippet else { continue };
                // What the snippet is before anything is typed into it has
                // to compile, and to do what it reads as.
                let text = format!("{before}{}{after}", expanded(snippet));
                let file_id = add_doc(&mut db, "a", &text);
                for _ in db.analyze_workspace() {}

                let doc = db.doc(file_id);
                let messages = doc.diagnostics().map(|x| format!("{:?}", x.message)).collect_vec();
                assert_eq!(messages, [""; 0], "{text}");
                clean.insert(&keyword.label);
            }
        }
        let mut snippets = KEYWORDS.iter().filter(|x| x.snippet.is_some());
        assert!(snippets.all(|x| clean.contains(&x.label)));
    }

    #[test]
    fn a_snippet_is_its_placeholders_until_something_is_typed() {
        let snippet = "for (int ${1:i} = ${2:0}; $1 < ${3:count}; $1++) {\n\t$0\n}";
        assert_eq!(expanded(snippet), "for (int i = 0; i < count; i++) {\n\t\n}");
        assert_eq!(expanded("fn ($1) -> ${2:value}"), "fn () -> value");
    }

    #[test]
    fn a_keyword_is_sorted_after_the_variables() {
        let list = items("int whole; wh§");
        assert_eq!(item(&list, "whole").sort_text.as_deref(), Some("0whole"));

        let word = item(&list, "while");
        assert_eq!(word.kind, Some(CompletionItemKind::Keyword));
        assert_eq!(word.sort_text.as_deref(), Some("1while"));
        assert_eq!((&word.insert_text, &word.insert_text_format), (&None, &None));

        let snippet = item(&list, "while (..) {..}");
        assert_eq!(snippet.kind, Some(CompletionItemKind::Snippet));
        assert_eq!(snippet.sort_text.as_deref(), Some("1while (..) {..}"));
        assert_eq!(snippet.insert_text.as_deref(), Some("while (${1:condition}) {\n\t$0\n}"));
        assert_eq!(snippet.insert_text_format, Some(InsertTextFormat::Snippet));

        let list = completion(&["name a; OnPackageD§"], |_| ()).unwrap();
        let snippet = item(&list, "OnPackageDone::.. {..}");
        assert_eq!(snippet.insert_text.as_deref(), Some("OnPackageDone::${1:form} {\n\t$0\n}"));
    }

    #[test]
    fn a_command_that_is_a_keyword_is_no_name() {
        // NVSE has these as commands, for the loops of the old syntax.
        for word in ["while", "break", "continue"] {
            let list = items(&format!("{word}§"));
            assert_eq!(item(&list, word).kind, Some(CompletionItemKind::Keyword), "{word}");
        }
        // A word that is a keyword in one place is a name in every other
        // one, and a command there if it is that.
        let list = items("MenuMod§");
        assert_eq!(item(&list, "MenuMode").kind, Some(CompletionItemKind::Function));
        // Where it is the keyword, it is no name.
        for word in ["MenuMode", "Function"] {
            let text = format!("name a; {}§", &word[..word.len() - 1]);
            let list = completion(&[&text], |_| ()).unwrap();
            assert_eq!(item(&list, word).kind, Some(CompletionItemKind::Keyword), "{word}");
        }
    }

    #[test]
    fn a_client_without_snippets_gets_the_words() {
        let mut db = Database::new();
        let (file_id, pos) = open_files(&mut db, &["name a; fn () { § }"]);
        let Some(CompletionResponse::CompletionList(list)) = db.doc(file_id).completion(pos, false)
        else {
            panic!("no completion")
        };
        assert_eq!(item(&list, "while").kind, Some(CompletionItemKind::Keyword));
        assert!(list.items.iter().all(|x| x.kind != Some(CompletionItemKind::Snippet)));
        assert!(list.items.iter().all(|x| x.insert_text.is_none()));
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
