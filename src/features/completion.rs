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
        // A command shows as its declaration.
        let (ty, signature, alias_of, from) = match global {
            Global::Script(file_id, x) => return self.declared(label, file_id, x, rank),
            Global::Command(x) => {
                let name = &x.decl.name;
                let alias_of = (label != *name).then(|| format!("Alias of: {name}\n"));
                let signature = Some(x.decl.signature(&label));
                (x.decl.ty(), signature, alias_of, self.db[x.source].name.as_str())
            }
            Global::Form(x) => (x.ty.clone(), None, None, self.db[x.source].name.as_str()),
            Global::Unknown(x) => (self.unknown_ty(x), None, None, UNDECLARED),
        };
        let shown = signature.unwrap_or_else(|| ty.to_string_with_name(&label));
        let alias_of = alias_of.unwrap_or_default();
        let detail = format!("{shown}\n\n{alias_of}From: {from}");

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
mod tests;
