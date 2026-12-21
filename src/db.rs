use std::{
    collections::{HashMap, HashSet},
    iter, mem,
    ops::{Index, IndexMut},
    sync::Arc,
};

use itertools::Either;
use la_arena::Arena;
use tower_lsp_server::gen_lsp_types::{Range, TextDocumentItem, Uri};
mod script;

use constraint::{Constraint, ExprTy};
pub use script::*;
use solve::Solution;
use ty::{Symbol, Ty};

use crate::{
    ast::AstNode,
    doc::{Doc, DocMeta, FileKey, LineIndex},
    game_data::{Command, FnData, Form, FormData, FormType, Returns, Source, SourceId},
    hir::*,
    tree_builder::parse_str,
};

/// The files of a workspace, and the names that all of them know. A global
/// name is one of four things, each with a place of its own, and is found by
/// what it is looked up as: see [`Database::global`]. The key of each is the
/// name [folded](fold_name).
#[derive(Debug)]
pub struct Database {
    pub files: Files,
    /// What declares the commands and the forms.
    pub sources: Arena<Source>,
    /// The commands, by their names and by their aliases.
    pub commands: HashMap<String, Command>,
    /// The aliases of commands as they are spelled, by their keys in
    /// `commands`.
    pub aliases: HashMap<String, String>,
    /// The forms of the game and its plugins, by their editor IDs.
    pub forms: HashMap<String, Form>,
    /// The files of the scripts, by the names of the scripts. The last file
    /// of a name is the script that the name means.
    scripts: HashMap<String, Vec<FileId>>,
    /// The names that scripts use and nothing declares.
    unknowns: HashMap<String, Unknown>,
    pub solution: Solution,
    /// The files that were removed since the constraints were last solved.
    /// The groups have their constraints until then.
    removed: Vec<FileId>,
}

impl Database {
    pub fn new() -> Self {
        Self {
            files: Files::default(),
            sources: Arena::new(),
            commands: HashMap::new(),
            aliases: HashMap::new(),
            forms: HashMap::new(),
            scripts: HashMap::new(),
            unknowns: HashMap::new(),
            solution: Solution::default(),
            removed: vec![],
        }
    }

    pub fn load_json(&mut self) {
        macro_rules! load {
            ($name:literal) => {
                let data = include_str!(concat!("../resources/forms/", $name, ".json"));
                let forms = serde_json::from_str::<Vec<FormData>>(data).unwrap();

                let source = self.add_source($name, true);
                for f in forms {
                    self.add_form(source, f.edid, Ty::form(f.type_));
                }
            };
        }

        load!("FalloutNV.esm");
        load!("DeadMoney.esm");
        load!("HonestHearts.esm");
        load!("OldWorldBlues.esm");
        load!("LonesomeRoad.esm");
        load!("GunRunnersArsenal.esm");
        load!("CaravanPack.esm");
        load!("ClassicPack.esm");
        load!("MercenaryPack.esm");
        load!("TribalPack.esm");

        load!("Fallout3.esm");
        load!("Anchorage.esm");
        load!("ThePitt.esm");
        load!("BrokenSteel.esm");
        load!("PointLookout.esm");
        load!("Zeta.esm");
        load!("TaleOfTwoWastelands.esm");
        load!("YUPTTW.esm");

        // The player's reference is hardcoded rather than in any plugin.
        let source = self.add_source("Hardcoded forms", false);
        for name in ["player", "PlayerREF"] {
            self.add_form(source, name.into(), Ty::form(FormType::ACHR));
        }

        self.load_functions();
    }

    pub fn load_functions(&mut self) {
        // The commands in the order of their files, each with its alias, and
        // where the last one of each name is.
        let mut commands: Vec<(Command, Option<String>)> = vec![];
        let mut by_name = HashMap::new();

        // The game's commands and xNVSE's are in every load order, and the
        // ones of a plugin are in those that have the plugin: whether one
        // adds the commands of a file is what goes after its name.
        macro_rules! load_fns {
            ($name:literal, $is_plugin:literal) => {
                let data = include_str!(concat!("../resources/functions/", $name, ".json"));
                let fns = serde_json::from_str::<Vec<FnData>>(data).unwrap();

                let source = self.add_source($name, $is_plugin);
                for f in fns.into_iter().filter(|x| x.name != NO_COMMAND) {
                    let (alias, returns) = (f.alias.clone(), Returns::from(&f.ret_type));
                    by_name.insert(fold_name(&f.name), commands.len());
                    commands.push((Command { decl: Arc::new(f.into()), source, returns }, alias));
                }
            };
        }

        load_fns!("Base game", false);
        load_fns!("JIP LN NVSE", true);
        load_fns!("JohnnyGuitarNVSE", true);
        load_fns!("kNVSE", true);
        load_fns!("lStewieAl's Tweaks", true);
        load_fns!("MCM Extensions", true);
        load_fns!("NVSE", false);
        load_fns!("ShowOffNVSE Plugin", true);
        load_fns!("ttw_nvse", true);

        // An override says more of a command than what the command comes
        // with does, and is the declaration of the command from then on.
        for mut decl in decl::overrides() {
            let Some(i) = by_name.get(&fold_name(&decl.name)) else { continue };
            let command = &mut commands[*i].0;

            decl.apply_tables();
            decl.receiver = decl.receiver.or(command.decl.receiver.clone());
            command.decl = Arc::new(decl);
        }

        for (command, alias) in commands {
            self.add_command(command, alias);
        }
    }

    pub fn add_source(&mut self, name: &str, is_plugin: bool) -> SourceId {
        SourceId(self.sources.alloc(Source { name: name.into(), is_plugin }))
    }

    pub fn add_form(&mut self, source: SourceId, name: String, ty: Ty) {
        self.forms.insert(fold_name(&name), Form { name, ty, source });
    }

    fn add_command(&mut self, command: Command, alias: Option<String>) {
        if let Some(alias) = alias {
            self.commands.insert(fold_name(&alias), command.clone());
            self.aliases.insert(fold_name(&alias), alias);
        }
        self.commands.insert(fold_name(&command.decl.name), command);
    }

    #[cfg(test)]
    pub fn add_test_fn(&mut self, source: SourceId, decl: decl::FnDecl) {
        let returns = Returns::Ambiguous;
        self.add_command(Command { decl: Arc::new(decl), source, returns }, None);
    }

    /// What a global name is the name of, where it is looked up as something.
    ///
    /// NVSE has a place for each kind of name, and looks into one of them by
    /// where the name is. What is known of a load order here is not all that
    /// is in it, so a name that isn't what its position asks for is whatever
    /// else has it. A name that nothing has is one that a script uses, if
    /// any does.
    pub fn global(&self, name: &str, pos: NamePos) -> Option<Global<'_>> {
        self.global_of(&fold_name(name), pos)
    }

    /// [`Self::global`] of the key of a name.
    pub fn global_of(&self, key: &str, pos: NamePos) -> Option<Global<'_>> {
        let script = || self.script(key);
        let command = || self.commands.get(key).map(Global::Command);
        let form = || self.forms.get(key).map(Global::Form);
        let unknown = || self.unknowns.get(key).map(|x| Global::Unknown(&x.spelling));

        let declared = match pos {
            NamePos::Value => script().or_else(form).or_else(command),
            NamePos::Callee => script().or_else(command).or_else(form),
            NamePos::Method => command().or_else(script).or_else(form),
        };
        declared.or_else(unknown)
    }

    /// The script of a name, which is the one of the last file that has it.
    fn script(&self, key: &str) -> Option<Global<'_>> {
        let file_id = *self.scripts.get(key)?.last()?;
        Some(Global::Script(file_id, self[file_id].hir.name?))
    }

    /// What the files that look a name up know of its script: the file that
    /// it is of, and what the file declares it as.
    fn script_decl(&self, key: &str) -> Option<(FileId, Ty)> {
        let file_id = *self.scripts.get(key)?.last()?;
        Some((file_id, self.doc(file_id).script_ty()))
    }

    /// The global names that start with a prefix, by their keys, each with
    /// what [`Self::global`] finds for it.
    pub fn globals<'a>(
        &'a self,
        prefix: &'a str,
        pos: NamePos,
    ) -> impl Iterator<Item = (&'a String, Global<'a>)> {
        // A name of more than one kind is one of them where it is looked up,
        // and is here as that one.
        let found = move |key: &'a String, is_kind: fn(&Global<'_>) -> bool| {
            let global = key.starts_with(prefix).then(|| self.global_of(key, pos))??;
            is_kind(&global).then_some((key, global))
        };

        let scripts = self.scripts.keys();
        let scripts = scripts.filter_map(move |x| found(x, |x| matches!(x, Global::Script(..))));
        let commands = self.commands.keys();
        let commands = commands.filter_map(move |x| found(x, |x| matches!(x, Global::Command(_))));
        let forms = self.forms.keys();
        let forms = forms.filter_map(move |x| found(x, |x| matches!(x, Global::Form(_))));
        let unknowns = self.unknowns.keys();
        let unknowns = unknowns.filter_map(move |x| found(x, |x| matches!(x, Global::Unknown(_))));

        scripts.chain(commands).chain(forms).chain(unknowns)
    }

    /// Adds a file, or gives the file that the URI names a new text. The URI
    /// is the file's from then on, however it was spelled before.
    pub fn add_doc(&mut self, doc: TextDocumentItem) -> FileId {
        let TextDocumentItem { uri, language_id, version, text } = doc;
        if let Some(old_file_id) = self.find_file(&uri) {
            self[old_file_id].meta.uri = uri;
            self.update_doc_text(old_file_id, text);

            return old_file_id;
        }

        let mut meta = DocMeta::new(uri, language_id);
        meta.version = version;

        let (root, diagnostics) = parse_str(&text);
        meta.diagnostics = diagnostics;

        let file_id = self.files.next_id();

        let (hir, script_db) = lower::lower(&text, file_id, root);
        let name = script_key(&hir, &script_db);

        let file_data = FileData {
            meta,
            lines: LineIndex::new(&text),
            text: text.into_boxed_str(),
            hir,
            script_db,
            types: HashMap::new(),
            name_types: HashMap::new(),
            constraints: vec![],
            unknowns: HashSet::new(),
            lookups: HashSet::new(),
            type_diagnostics: vec![],
        };
        self.files.push(file_data);
        self.index_syntax(file_id);

        // The files that use the name were analyzed without the script.
        if let Some(name) = name {
            self.name_changed(&name);
            self.register_script(file_id, name);
        }

        file_id
    }

    /// Removes a file, and with it what it gave the others: its script,
    /// whose name is left to the file that had it before, and its uses of
    /// the names that nothing declares. The files that looked its script up
    /// are analyzed again by the next analysis, which also takes its
    /// constraints out of their groups.
    pub fn remove_doc(&mut self, file_id: FileId) {
        if let Some(name) = script_key(&self[file_id].hir, &self[file_id].script_db) {
            let old_decl = self.script_decl(&name);
            self.unregister_script(file_id, &name);
            if self.script_decl(&name) != old_decl {
                self.name_changed(&name);
            }
        }
        self.set_file_unknowns(file_id, HashSet::new());

        self.files.remove(file_id);
        self.removed.push(file_id);
    }

    pub fn update_doc_text(&mut self, file_id: FileId, new_text: String) {
        let (root, diagnostics) = parse_str(&new_text);
        let (hir, script_db) = lower::lower(&new_text, file_id, root);

        // The names that the edit can change the script of: the one that the
        // file gives its script, and the one that it gave it before.
        let old_name = script_key(&self[file_id].hir, &self[file_id].script_db);
        let name = script_key(&hir, &script_db);
        let names = [&old_name, &name];
        let old_decls = names.map(|x| self.script_decl(x.as_deref()?));

        if let Some(old_name) = &old_name
            && name.as_ref() != Some(old_name)
        {
            self.unregister_script(file_id, old_name);
        }
        if let Some(name) = &name {
            self.register_script(file_id, name.clone());
        }

        self[file_id].meta.diagnostics = diagnostics;
        self[file_id].meta.modified = true;
        self[file_id].lines = LineIndex::new(&new_text);
        self[file_id].text = new_text.into_boxed_str();
        self[file_id].hir = hir;
        self[file_id].script_db = script_db;
        self[file_id].types.clear();
        self[file_id].name_types.clear();

        self.index_syntax(file_id);

        // Other files check their calls against the script's declaration.
        for (name, old_decl) in names.into_iter().zip(old_decls) {
            if let Some(name) = name
                && self.script_decl(name) != old_decl
            {
                self.name_changed(name);
            }
        }
    }

    /// Has the files that look a global name up analyzed again, which is to
    /// follow every change of what the name means to them: its script is of
    /// another file, is declared as something else, or is no more.
    fn name_changed(&mut self, key: &str) {
        for file in self.files.iter_mut() {
            file.meta.modified |= file.lookups.contains(key);
        }
    }

    fn index_syntax(&mut self, file_id: FileId) {
        let script_db = &self[file_id].script_db;
        let mut map = HashMap::new();

        for hir_node in HirNode::Script(file_id).dfs(self, script_db) {
            if let Some(node) = hir_node.node(self, script_db) {
                map.entry(Arc::as_ptr(node.syntax()) as usize).or_insert(hir_node);
            }
        }

        self[file_id].script_db.syntax_to_hir_map = map;
    }

    /// Makes a file the script of a name, over any other file that has the
    /// name.
    fn register_script(&mut self, file_id: FileId, key: String) {
        let files = self.scripts.entry(key).or_default();
        files.retain(|x| *x != file_id);
        files.push(file_id);
    }

    /// Takes the name of its script from a file, which leaves the name to
    /// the file that had it before, if there is one.
    fn unregister_script(&mut self, file_id: FileId, key: &str) {
        let Some(files) = self.scripts.get_mut(key) else { return };
        files.retain(|x| *x != file_id);
        if files.is_empty() {
            self.scripts.remove(key);
        }
    }

    /// Analyzes the modified files, yielding each one with the number of files
    /// in the workspace. Their constraints are solved after the last one,
    /// with the ones of other files that they have to do with.
    pub fn analyze_workspace(&mut self) -> impl Iterator<Item = (usize, FileId)> + '_ {
        gen {
            let file_ids = self.files.ids().collect::<Vec<_>>();
            let file_count = file_ids.len();
            let mut analyzed = vec![];

            for file_id in file_ids {
                if self[file_id].meta.modified {
                    self.analyze_file(file_id);
                    analyzed.push(file_id);
                    yield (file_count, file_id);
                }
            }

            // A file that is gone has no constraints any more, which the
            // groups are told like what an analysis leaves of a file.
            analyzed.extend_from_slice(&self.removed);
            if !analyzed.is_empty() {
                // A file stays modified until its constraints are solved, so
                // an analysis that is dropped before this leaves it to the
                // next one, and a removed file with it.
                let files = &self.files;
                let constraints = |x| files.get(x).map_or(&[][..], |x| &x.constraints);
                self.solution.update(&analyzed, constraints);
                self.removed.clear();

                for file in self.files.iter_mut() {
                    file.meta.modified = false;
                }
            }
        }
    }

    fn analyze_file(&mut self, file_id: FileId) {
        let result = infer::infer(&self.doc(file_id));
        result.apply(self, file_id);
    }

    pub fn set_file_unknowns(&mut self, file_id: FileId, unknowns: HashSet<String>) {
        // Sorted, so that the spelling a name is first seen with doesn't
        // depend on the order of a set.
        let mut spellings = Vec::from_iter(unknowns);
        spellings.sort();

        let mut unknowns = HashSet::new();
        for spelling in spellings {
            let name = fold_name(&spelling);
            if !unknowns.insert(name.clone()) {
                continue;
            }

            // The key is folded, so the name keeps a spelling to show.
            let unknown = self.unknowns.entry(name).or_insert(Unknown { spelling, files: 0 });
            unknown.files += 1;
        }

        for name in mem::replace(&mut self[file_id].unknowns, unknowns) {
            let unknown = self.unknowns.get_mut(&name).expect("unknown name without uses");
            unknown.files -= 1;

            if unknown.files == 0 {
                self.unknowns.remove(&name);
            }
        }
    }

    /// The file that a URI names, in whatever way the URI is spelled.
    pub fn find_file(&self, uri: &Uri) -> Option<FileId> {
        let key = FileKey::new(uri);
        self.files.ids().find(|x| self[*x].meta.key == key)
    }

    pub fn doc(&self, file_id: FileId) -> Doc<'_> {
        Doc { file_id, db: self }
    }

    /// The names that are bound to a symbol, in the order of the files and
    /// of their text: its uses, and its declaration if a file has one.
    pub fn references(&self, symbol: &Symbol) -> Vec<Reference> {
        // A variable is only known to its own script. A script is known to
        // all of them, like the names that no file declares.
        let files = match symbol {
            Symbol::Local(file_id, name) if self[*file_id].hir.name != Some(*name) => {
                Either::Left(iter::once(*file_id))
            }
            _ => Either::Right(self.files.ids()),
        };

        let mut references = vec![];
        for file_id in files {
            let doc = self.doc(file_id);
            let script_db = &doc.script_db;

            for node in HirNode::Script(file_id).dfs(self, script_db) {
                let (name, is_decl) = match node {
                    HirNode::Name(x) => (x.lookup(script_db).node.syntax(), true),
                    HirNode::Expr(x) => match x.lookup(script_db) {
                        Expr::NameRef(x) => (x.node.syntax(), false),
                        _ => continue,
                    },
                    _ => continue,
                };
                if doc.resolve(node).as_ref() == Some(symbol) {
                    references.push(Reference { file_id, range: doc.range_of(name), is_decl });
                }
            }
        }
        references.sort_by_key(|x| (x.file_id.0, x.range.start));

        references
    }
}

/// A name in a file that is bound to a symbol.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Reference {
    pub file_id: FileId,
    pub range: Range,
    /// Whether the name declares the symbol, rather than uses it.
    pub is_decl: bool,
}

impl Index<FileId> for Database {
    type Output = FileData;

    fn index(&self, index: FileId) -> &Self::Output {
        &self.files[index]
    }
}

impl IndexMut<FileId> for Database {
    fn index_mut(&mut self, index: FileId) -> &mut Self::Output {
        &mut self.files[index]
    }
}

impl Index<SourceId> for Database {
    type Output = Source;

    fn index(&self, index: SourceId) -> &Self::Output {
        &self.sources[index.0]
    }
}

/// The files of a database, each in the place that its [`FileId`] numbers.
/// A file that is removed leaves its place empty, and no other file takes
/// it: the constraints of a file name the type variables of other files by
/// their IDs, so an ID is of one file for good.
#[derive(Debug, Default)]
pub struct Files(Vec<Option<FileData>>);

impl Files {
    /// The ID of the file that is added next, which its script is lowered
    /// with before it is added.
    fn next_id(&self) -> FileId {
        FileId(self.0.len())
    }

    fn push(&mut self, file: FileData) {
        self.0.push(Some(file));
    }

    fn remove(&mut self, id: FileId) {
        let file = self.0[id.0].take();
        assert!(file.is_some(), "the file was removed before");
    }

    /// The file of an ID, or nothing for one that was removed.
    pub fn get(&self, id: FileId) -> Option<&FileData> {
        self.0.get(id.0)?.as_ref()
    }

    /// The IDs of the files, in the order that the files were added in.
    pub fn ids(&self) -> impl Iterator<Item = FileId> {
        self.0.iter().enumerate().filter(|x| x.1.is_some()).map(|x| FileId(x.0))
    }

    /// The files, in the order that they were added in.
    #[cfg(test)]
    pub fn iter(&self) -> impl Iterator<Item = &FileData> {
        self.0.iter().flatten()
    }

    fn iter_mut(&mut self) -> impl Iterator<Item = &mut FileData> {
        self.0.iter_mut().flatten()
    }
}

impl Index<FileId> for Files {
    type Output = FileData;

    fn index(&self, index: FileId) -> &Self::Output {
        self.0[index.0].as_ref().expect("the file was removed")
    }
}

impl IndexMut<FileId> for Files {
    fn index_mut(&mut self, index: FileId) -> &mut Self::Output {
        self.0[index.0].as_mut().expect("the file was removed")
    }
}

#[derive(Debug)]
pub struct FileData {
    pub meta: DocMeta,
    pub text: Box<str>,
    pub lines: LineIndex,
    pub hir: Script,
    pub script_db: ScriptDatabase,
    pub types: HashMap<ExprId, ExprTy>,
    pub name_types: HashMap<NameId, Ty>,
    pub constraints: Vec<Constraint>,
    pub unknowns: HashSet<String>,
    /// The global names that the analysis of the file looked up, by their
    /// keys. It is all that the analysis knows of other files, so the file
    /// is analyzed again when what one of the names means changes.
    pub lookups: HashSet<String>,
    pub type_diagnostics: Vec<infer::TypeDiagnostic>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileId(pub usize);

/// Where a global name is, which is what says what it is the name of.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NamePos {
    /// On its own, where NVSE takes it for a form, which a script is one of.
    /// A command of the name is one that isn't called yet.
    Value,
    /// Before the arguments of a call. A script is called by its name like a
    /// command is, and is what the name of both means.
    Callee,
    /// Before the arguments of a call on a reference, which is of a command.
    Method,
}

/// What a global name is the name of. Its [`Symbol`] is what tells it from
/// any other one.
#[derive(Debug, Clone, Copy)]
pub enum Global<'a> {
    /// The script of a file, with the name that the file gives it.
    Script(FileId, NameId),
    Command(&'a Command),
    Form(&'a Form),
    /// What nothing declares, as the scripts that use it first spell it.
    Unknown(&'a str),
}

impl Global<'_> {
    pub fn symbol(&self) -> Symbol {
        match *self {
            Self::Script(file_id, name) => Symbol::Local(file_id, name),
            Self::Command(x) => Symbol::Command(x.decl.name.clone()),
            Self::Form(x) => Symbol::Form(x.name.clone()),
            Self::Unknown(x) => Symbol::Unknown(x.into()),
        }
    }
}

/// A name that scripts use and nothing declares.
#[derive(Debug)]
struct Unknown {
    spelling: String,
    /// How many files use the name.
    files: usize,
}

/// The name that a plugin gave the command it keeps for an opcode whose own
/// command is gone, which does nothing. JIP LN NVSE registers its ones as
/// `NONE` by now, which is what its declarations here have. Those of another
/// plugin that still have this name are left out: what the plugin registers
/// today is not known, and a load order has no command of this name unless
/// its plugins are old ones.
const NO_COMMAND: &str = "EmptyCommand";

/// The key of a global name. Commands, forms and scripts are case-insensitive,
/// unlike variables.
pub fn fold_name(name: &str) -> String {
    name.to_ascii_lowercase()
}

/// The key of the name that a file gives its script.
fn script_key(hir: &Script, script_db: &ScriptDatabase) -> Option<String> {
    Some(fold_name(&hir.name?.lookup(script_db).name))
}

pub trait Lookup {
    type DB;
    type Output;
    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output;
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{hir::constraint::TyVar, test_support::add_doc};

    #[test]
    fn a_file_is_found_by_every_spelling_of_its_uri() {
        let uri = |x: &str| Uri::parse(x).unwrap();
        let doc = |x: &str, text: &str| TextDocumentItem {
            uri: uri(x),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        };
        let mut db = Database::new();

        // As the server spells the path of a file it finds, and then as VS
        // Code spells it when it opens the file. The path is one on Windows
        // and elsewhere.
        let server = "file:///C:/ws%20(x86)/a.gek";
        let client = "file:///C%3A/ws%20%28x86%29/a.gek";
        let file_id = db.add_doc(doc(server, "name a;"));
        assert_eq!(db.find_file(&uri(client)), Some(file_id));

        assert_eq!(db.add_doc(doc(client, "name b;")), file_id);
        assert_eq!(db.files.ids().count(), 1);
        assert_eq!(&*db[file_id].text, "name b;");
        assert_eq!(db[file_id].meta.uri, uri(client));
        assert_eq!(db.find_file(&uri(server)), Some(file_id));
        // The letter of a drive is in either case, where there are drives.
        let lower = db.find_file(&uri("file:///c%3A/ws%20%28x86%29/a.gek"));
        assert_eq!(lower, cfg!(windows).then_some(file_id));

        // Other files, and what isn't a file.
        assert_eq!(db.find_file(&uri("file:///C:/ws%20(x86)/b.gek")), None);
        assert_eq!(db.find_file(&uri("untitled:C:/ws%20(x86)/a.gek")), None);
        let untitled = db.add_doc(doc("untitled:Untitled-1", "name c;"));
        assert_ne!(untitled, file_id);
        assert_eq!(db.find_file(&uri("untitled:Untitled-1")), Some(untitled));
        assert_eq!(db.find_file(&uri("untitled:Untitled-2")), None);
    }

    /// The kind of what a name is in a position.
    fn kind(db: &Database, name: &str, pos: NamePos) -> &'static str {
        match db.global(name, pos) {
            Some(Global::Script(..)) => "script",
            Some(Global::Command(_)) => "command",
            Some(Global::Form(_)) => "form",
            Some(Global::Unknown(_)) => "unknown",
            None => "nothing",
        }
    }

    const EVERYWHERE: [NamePos; 3] = [NamePos::Value, NamePos::Callee, NamePos::Method];

    #[test]
    fn a_script_and_a_command_of_its_name_are_both_there() {
        let mut db = Database::new();
        db.load_functions();
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "GetSelf", x)), ["command"; 3]);

        // Typing `name GetSelfHelper` passes through `name GetSelf`. The
        // script is what the name is called as, and no command that a
        // reference is called with.
        let file = add_doc(&mut db, "a", "name GetSelf");
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "getself", x)), ["script", "script", "command"]);

        db.update_doc_text(file, "name GetSelfHelper;".into());
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "GetSelf", x)), ["command"; 3]);
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "GetSelfHelper", x)), ["script"; 3]);
    }

    #[test]
    fn a_command_keeps_where_it_comes_from() {
        let mut db = Database::new();
        db.load_functions();
        let from = |db: &Database, name: &str| {
            let command = &db.commands[name];
            let source = &db[command.source];
            (command.decl.name.clone(), source.name.clone(), source.is_plugin)
        };
        assert_eq!(from(&db, "getself"), ("GetSelf".into(), "Base game".into(), false));
        // An alias is a name of its command, and an override is the command
        // that it is of.
        assert_eq!(from(&db, "r"), ("Rand".into(), "NVSE".into(), false));
        assert_eq!(from(&db, "typeof"), ("TypeOf".into(), "NVSE".into(), false));
        assert_eq!(db.commands["typeof"].decl.source, decl::DeclSource::Override);
        assert_eq!(from(&db, "getlsx"), ("GetLeftStickX".into(), "JIP LN NVSE".into(), true));
    }

    #[test]
    fn a_command_for_an_opcode_without_one_has_the_name_it_is_registered_with() {
        let mut db = Database::new();
        db.load_functions();
        assert_eq!(EVERYWHERE.map(|x| kind(&db, NO_COMMAND, x)), ["nothing"; 3]);

        // JIP LN NVSE has a command of this name for each of its opcodes that
        // have no other one, and it is a command like any other.
        let command = &db.commands["none"];
        assert_eq!(command.decl.name, "NONE");
        assert_eq!(
            (db[command.source].name.as_str(), db[command.source].is_plugin),
            ("JIP LN NVSE", true)
        );
    }

    #[test]
    fn a_form_and_a_command_of_its_name_are_both_there() {
        let mut db = Database::new();
        db.load_json();
        // An idle of the game, which a command has the name of. A name on
        // its own is a form, and one that is called is a command.
        for name in ["StartCannibal", "startcannibal"] {
            assert_eq!(EVERYWHERE.map(|x| kind(&db, name, x)), ["form", "command", "command"]);
        }
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "VNPCFollowers", x)), ["form"; 3]);
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "Player", x)), ["form"; 3]);
        // A command that isn't called yet is still the command.
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "GetSelf", x)), ["command"; 3]);
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "NoSuchForm", x)), ["nothing"; 3]);

        add_doc(&mut db, "a", "name MyScript; fn () { MyGlobal = 1; }");
        for _ in db.analyze_workspace() {}
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "myscript", x)), ["script"; 3]);
        // A name that is only used is one that nothing is known of.
        assert_eq!(EVERYWHERE.map(|x| kind(&db, "MyGlobal", x)), ["unknown"; 3]);
    }

    #[test]
    fn every_global_name_is_listed_once() {
        let mut db = Database::new();
        db.load_json();
        add_doc(&mut db, "a", "name GetSelf; fn () { StartCannibalNow = 1; }");
        for _ in db.analyze_workspace() {}

        // The kinds that a name is listed as in a position.
        let listed = |name: &str, pos| {
            let names = db.globals(name, pos).filter(|x| x.0 == name).map(|(key, x)| {
                // Each is what the name is in the position.
                let global = db.global(key, pos).unwrap();
                assert_eq!(mem::discriminant(&x), mem::discriminant(&global));
                kind(&db, key, pos)
            });
            names.collect::<Vec<_>>()
        };

        assert_eq!(listed("getself", NamePos::Callee), ["script"]);
        assert_eq!(listed("getself", NamePos::Method), ["command"]);
        assert_eq!(listed("startcannibal", NamePos::Value), ["form"]);
        assert_eq!(listed("startcannibal", NamePos::Callee), ["command"]);
        assert_eq!(listed("startcannibalnow", NamePos::Callee), ["unknown"]);
        // A name is found by what it starts with.
        assert!(db.globals("startcannibaln", NamePos::Value).any(|x| x.0 == "startcannibalnow"));
        assert!(db.globals("x", NamePos::Value).all(|x| x.0.starts_with('x')));
    }

    #[test]
    fn scripts_of_the_same_name_take_over_from_each_other() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name foo; fn () {}");
        let b = add_doc(&mut db, "b", "name Foo; fn () {}");
        let owner = |db: &Database| match db.global("foo", NamePos::Callee) {
            Some(Global::Script(file_id, _)) => Some(file_id),
            _ => None,
        };
        assert_eq!(owner(&db), Some(b));

        db.update_doc_text(b, "name bar; fn () {}".into());
        assert_eq!(owner(&db), Some(a));

        // A script that lost the name has nothing to give back.
        let c = add_doc(&mut db, "c", "name foo; fn () {}");
        db.update_doc_text(a, "name baz; fn () {}".into());
        assert_eq!(owner(&db), Some(c));

        db.update_doc_text(c, "name qux; fn () {}".into());
        assert_eq!(owner(&db), None);

        // The file that names its script last is the script of the name.
        db.update_doc_text(a, "name bar; fn () {}".into());
        assert_eq!(owner(&db), None);
        let bar = |db: &Database| match db.global("bar", NamePos::Callee) {
            Some(Global::Script(file_id, _)) => Some(file_id),
            _ => None,
        };
        assert_eq!(bar(&db), Some(a));
        db.update_doc_text(b, "name bar; fn (int x) {}".into());
        assert_eq!(bar(&db), Some(b));
    }

    #[test]
    fn a_new_script_is_checked_against_by_its_callers() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name a; fn () { b(\"\"); }");
        for _ in db.analyze_workspace() {}
        assert_eq!(db[a].type_diagnostics, []);

        add_doc(&mut db, "b", "name b; fn (int x) {}");
        for _ in db.analyze_workspace() {}
        assert_eq!(db[a].type_diagnostics.len(), 1);
    }

    #[test]
    fn a_removed_file_is_gone_with_what_it_gave_the_others() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name foo; fn (int x) {}");
        let b = add_doc(&mut db, "b", "name foo; fn (string x) { MyGlobal = x; }");
        let c = add_doc(&mut db, "c", "name c; fn () { foo(\"\"); }");
        for _ in db.analyze_workspace() {}
        assert_eq!(db[c].type_diagnostics, []);
        assert!(db.global("myglobal", NamePos::Value).is_some());

        // The name is left to the file that had it before, which the file
        // that calls the script is checked against from then on.
        db.remove_doc(b);
        assert_eq!(modified(&db), [c]);
        for _ in db.analyze_workspace() {}
        assert!(matches!(db.global("foo", NamePos::Callee), Some(Global::Script(x, _)) if x == a));
        assert_eq!(db[c].type_diagnostics.len(), 1);
        // A name that only the file used is none any more.
        assert!(db.global("myglobal", NamePos::Value).is_none());

        // Without a script, the name is one that nothing declares.
        db.remove_doc(a);
        for _ in db.analyze_workspace() {}
        assert!(matches!(db.global("foo", NamePos::Callee), Some(Global::Unknown("foo"))));
        assert_eq!(db[c].type_diagnostics, []);
        assert_eq!(db.references(&Symbol::Unknown("foo".into())).len(), 1);

        // The files are found no more, and no other file gets their IDs.
        let uri = |x: &str| Uri::parse(&format!("file:///{x}")).unwrap();
        assert_eq!(db.files.ids().collect::<Vec<_>>(), [c]);
        assert_eq!((db.find_file(&uri("a")), db.find_file(&uri("b"))), (None, None));
        assert!(db.files.get(a).is_none() && db.files.get(c).is_some());
        assert_eq!(add_doc(&mut db, "a", "name a;"), FileId(3));
        assert_eq!(db.find_file(&uri("a")), Some(FileId(3)));
    }

    #[test]
    fn a_script_that_another_one_has_the_name_of_is_removed_without_a_trace() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name foo; fn (int x) {}");
        let b = add_doc(&mut db, "b", "name foo; fn (string x) {}");
        add_doc(&mut db, "c", "name c; fn () { foo(\"\"); }");
        for _ in db.analyze_workspace() {}

        // The name was of the other file, and is still.
        db.remove_doc(a);
        assert_eq!(modified(&db), []);
        assert!(matches!(db.global("foo", NamePos::Callee), Some(Global::Script(x, _)) if x == b));
    }

    /// The files that the next analysis takes.
    fn modified(db: &Database) -> Vec<FileId> {
        db.files.ids().filter(|x| db[*x].meta.modified).collect()
    }

    #[test]
    fn a_script_is_checked_against_again_by_the_files_that_name_it() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name a; fn () { b(\"\"); }");
        let b = add_doc(&mut db, "b", "name b; fn (string x) {}");
        let c = add_doc(&mut db, "c", "name c; fn () { d(1); }");
        for _ in db.analyze_workspace() {}
        assert_eq!(modified(&db), []);

        // What the script does is its own.
        db.update_doc_text(b, "name b; fn (string x) { x = \"\"; }".into());
        assert_eq!(modified(&db), [b]);
        for _ in db.analyze_workspace() {}

        // What it takes is also of the file that calls it.
        db.update_doc_text(b, "name b; fn (int x) {}".into());
        assert_eq!(modified(&db), [a, b]);
        for _ in db.analyze_workspace() {}
        assert_eq!(db[a].type_diagnostics.len(), 1);

        // Another name is one script less for the file that had it by the
        // old one, and one more for the file that names the new one.
        db.update_doc_text(b, "name d; fn (int x) {}".into());
        assert_eq!(modified(&db), [a, b, c]);
        for _ in db.analyze_workspace() {}
        assert_eq!(db[a].type_diagnostics, []);

        // A new file is the script of what named nothing so far.
        add_doc(&mut db, "e", "name b; fn (int x) {}");
        assert_eq!(modified(&db), [a, FileId(3)]);
    }

    #[test]
    fn a_script_that_takes_a_name_over_is_checked_against() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name foo; fn (int x) {}");
        add_doc(&mut db, "b", "name foo; fn (string x) {}");
        let c = add_doc(&mut db, "c", "name c; fn () { foo(\"\"); }");
        for _ in db.analyze_workspace() {}
        assert_eq!(db[c].type_diagnostics, []);

        // The file is the script of the name for being the last that names
        // it, with its script declared as it was.
        db.update_doc_text(a, "name foo; fn (int x) { x = 1; }".into());
        assert_eq!(modified(&db), [a, c]);
        for _ in db.analyze_workspace() {}
        assert_eq!(db[c].type_diagnostics.len(), 1);
    }

    #[test]
    fn unknown_names_keep_a_spelling() {
        let mut db = Database::new();
        add_doc(&mut db, "a", "name a; fn () { MyGlobal = 1; myglobal = 2; }");
        for _ in db.analyze_workspace() {}

        let global = db.global("myglobal", NamePos::Value);
        assert!(matches!(global, Some(Global::Unknown("MyGlobal"))));

        // The name is gone with the last file that uses it.
        add_doc(&mut db, "a", "name a; fn () {}");
        for _ in db.analyze_workspace() {}
        assert!(db.global("myglobal", NamePos::Value).is_none());
    }

    #[test]
    fn an_analysis_dropped_early_is_finished_by_the_next() {
        let mut db = Database::new();
        add_doc(&mut db, "a", "name a; fn () { foo = 1; }");

        // Stops after the file, before the constraints are solved.
        db.analyze_workspace().next();
        for _ in db.analyze_workspace() {}

        let foo = TyVar::global("foo");
        assert_eq!(db.solution.resolve(&Ty::Any, Some(&foo)).ty, Ty::number());
    }
}
