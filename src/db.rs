use std::{
    collections::{HashMap, HashSet},
    mem,
    ops::{Index, IndexMut},
    sync::Arc,
};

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
    game_data::{FnData, FormData, FormType, GlobalsDatabase, GlobalsDatabaseId},
    hir::*,
    tree_builder::parse_str,
};

#[derive(Debug)]
pub struct Database {
    pub files: Vec<FileData>,
    pub globals: HashMap<String, Symbol>,
    /// The aliases of commands as they are spelled, by their keys in
    /// `globals`, where the symbols have the names of the commands.
    pub aliases: HashMap<String, String>,
    /// The commands by their names and their aliases, as `globals` has them.
    /// A script or an override of the same name doesn't hide a command here,
    /// as it doesn't from NVSE's compiler.
    pub commands: HashMap<String, Command>,
    pub globals_dbs: Arena<GlobalsDatabase>,
    pub globals_db_name_map: HashMap<String, GlobalsDatabaseId>,
    unknown_uses: HashMap<String, usize>,
    /// The commands and forms that scripts of the same name hide.
    shadowed: HashMap<String, Symbol>,
    pub solution: Solution,
}

impl Database {
    pub fn new() -> Self {
        let mut this = Self {
            files: vec![],
            globals: HashMap::new(),
            aliases: HashMap::new(),
            commands: HashMap::new(),
            globals_dbs: Arena::new(),
            globals_db_name_map: HashMap::new(),
            unknown_uses: HashMap::new(),
            shadowed: HashMap::new(),
            solution: Solution::default(),
        };

        this.add_globals_db("Scriptrunner");

        this
    }

    pub fn load_json(&mut self) {
        macro_rules! load {
            ($name:literal) => {
                let data = include_str!(concat!("../resources/forms/", $name, ".json"));
                let forms = serde_json::from_str::<Vec<FormData>>(data).unwrap();

                let db = self.add_plugin_globals_db($name);
                for f in forms {
                    let edid = f.edid.clone();
                    self[db].add_global(edid.clone(), Ty::form(f.type_));
                    self.globals.insert(fold_name(&edid), Symbol::Global(db, edid));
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
        let db = self.add_globals_db("Hardcoded forms");
        for name in ["player", "PlayerREF"] {
            self[db].add_global(name.into(), Ty::form(FormType::ACHR));
            self.globals.insert(fold_name(name), Symbol::Global(db, name.into()));
        }

        self.load_functions();
    }

    pub fn load_functions(&mut self) {
        // The game's commands and xNVSE's are in every load order, and the
        // ones of a plugin are in those that have the plugin: whether one
        // adds the commands of a file is what goes after its name.
        macro_rules! load_fns {
            ($name:literal, $is_plugin:literal) => {
                let data = include_str!(concat!("../resources/functions/", $name, ".json"));
                let forms = serde_json::from_str::<Vec<FnData>>(data).unwrap();

                let db = self.add_globals_db($name);
                for f in forms.into_iter().filter(|x| x.name != NO_COMMAND) {
                    let name = f.name.clone();
                    let command = Command { name: name.clone(), source: db, is_plugin: $is_plugin };
                    if let Some(alias) = &f.alias {
                        self.globals.insert(fold_name(alias), Symbol::Global(db, name.clone()));
                        self.aliases.insert(fold_name(alias), alias.clone());
                        self.commands.insert(fold_name(alias), command.clone());
                    }
                    self.commands.insert(fold_name(&name), command);
                    self[db].add_fn(f.into());
                    self.globals.insert(fold_name(&name), Symbol::Global(db, name));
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

        let overrides = self.add_globals_db("Overrides");
        for mut decl in decl::overrides() {
            decl.apply_tables();
            let bundled = self.globals.get(&fold_name(&decl.name)).and_then(|x| match x {
                Symbol::Global(db, name) => self[*db].fns.get(name),
                Symbol::Local(..) => None,
            });
            decl.receiver = decl.receiver.or(bundled.and_then(|x| x.receiver.clone()));

            let name = decl.name.clone();
            self[overrides].add_fn(decl);
            self.globals.insert(fold_name(&name), Symbol::Global(overrides, name));
        }

        // Aliases still point at what the overrides replaced.
        let fns = &self.globals_dbs[overrides.0].fns;
        for symbol in self.globals.values_mut() {
            if let Symbol::Global(db, name) = symbol
                && fns.contains_key(name)
            {
                *db = overrides;
            }
        }
    }

    /// Whether a plugin has a form of this name, or the workspace a script.
    /// A command of the same name hides the form in `globals`.
    pub fn has_form(&self, name: &str) -> bool {
        match self.globals.get(&fold_name(name)) {
            Some(Symbol::Local(..)) => true,
            Some(Symbol::Global(gdb_id, name)) if !self[*gdb_id].fns.contains_key(name) => {
                self[*gdb_id].get(name).is_some()
            }
            // There are few such commands, and far fewer are looked up here.
            Some(Symbol::Global(..)) => {
                let has_form = |x: &GlobalsDatabase| {
                    x.from_plugin && x.type_map.keys().any(|x| x.eq_ignore_ascii_case(name))
                };
                self.globals_dbs.values().any(has_form)
            }
            None => false,
        }
    }

    #[cfg(test)]
    pub fn add_test_fn(&mut self, db: GlobalsDatabaseId, decl: decl::FnDecl) {
        let name = decl.name.clone();
        self[db].add_fn(decl);
        self.globals.insert(fold_name(&name), Symbol::Global(db, name));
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

        let file_id = FileId(self.files.len());

        let (hir, script_db) = lower::lower(&text, file_id, root);
        let was_bound = self.register_script_name(file_id, &hir, &script_db);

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
            type_diagnostics: vec![],
        };
        self.files.push(file_data);
        self.index_syntax(file_id);

        // The files that use the name were analyzed without the script.
        if was_bound {
            for file in &mut self.files {
                file.meta.modified = true;
            }
        }

        file_id
    }

    pub fn add_globals_db(&mut self, name: &str) -> GlobalsDatabaseId {
        let db = GlobalsDatabaseId(self.globals_dbs.alloc(GlobalsDatabase::new(name.into())));
        self.globals_db_name_map.insert(name.into(), db);
        db
    }

    pub fn add_plugin_globals_db(&mut self, name: &str) -> GlobalsDatabaseId {
        let db = self.add_globals_db(name);
        self[db].from_plugin = true;
        db
    }

    pub fn globals_db(&self, name: &str) -> Option<GlobalsDatabaseId> {
        self.globals_db_name_map.get(name).copied()
    }

    pub fn update_doc_text(&mut self, file_id: FileId, new_text: String) {
        let (root, diagnostics) = parse_str(&new_text);
        let old_script = self.doc(file_id).script_decl();

        let (hir, script_db) = lower::lower(&new_text, file_id, root);
        let name = hir.name.map(|x| fold_name(&x.lookup(&script_db).name));
        if let Some((old_name, _)) = &old_script
            && name.as_ref() != Some(old_name)
        {
            self.unregister_script_name(file_id, old_name);
        }
        self.register_script_name(file_id, &hir, &script_db);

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
        if self.doc(file_id).script_decl() != old_script {
            for file in &mut self.files {
                file.meta.modified = true;
            }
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

    /// Binds a script's name, over anything else that has it. Returns whether
    /// anything did, as a name that nothing has is a name that nothing uses.
    fn register_script_name(
        &mut self,
        file_id: FileId,
        hir: &Script,
        script_db: &ScriptDatabase,
    ) -> bool {
        let Some(name) = hir.name else { return false };
        let key = fold_name(&name.lookup(script_db).name);
        let unknowns = self.globals_db("Scriptrunner").unwrap();

        let hidden = self.globals.insert(key.clone(), Symbol::Local(file_id, name));
        let was_bound = hidden.is_some();
        match hidden {
            // Another script is found again by its file, and an unknown name
            // comes back with the files that use it.
            None | Some(Symbol::Local(..)) => (),
            Some(Symbol::Global(id, _)) if id == unknowns => (),
            Some(symbol) => {
                self.shadowed.insert(key, symbol);
            }
        }

        was_bound
    }

    /// Unbinds a script's name, giving it back to whatever else has it.
    fn unregister_script_name(&mut self, file_id: FileId, key: &str) {
        // Another script of the same name took it over.
        if !matches!(self.globals.get(key), Some(Symbol::Local(id, _)) if *id == file_id) {
            return;
        }

        let other_script = self.files.iter().enumerate().find_map(|(i, file)| {
            let name = file.hir.name.filter(|_| i != file_id.0)?;
            let is_same = name.lookup(&file.script_db).name.eq_ignore_ascii_case(key);
            is_same.then_some(Symbol::Local(FileId(i), name))
        });
        match other_script.or_else(|| self.shadowed.remove(key)) {
            Some(symbol) => self.globals.insert(key.into(), symbol),
            None => self.globals.remove(key),
        };
    }

    /// Analyzes the modified files, yielding each one with the number of files
    /// in the workspace. The constraints are solved after the last one.
    pub fn analyze_workspace(&mut self) -> impl Iterator<Item = (usize, FileId)> + '_ {
        gen {
            let file_count = self.files.len();
            let mut changed = false;

            for i in 0..file_count {
                let file_id = FileId(i);
                if self[file_id].meta.modified {
                    self.analyze_file(file_id);
                    changed = true;
                    yield (file_count, file_id);
                }
            }

            if changed {
                self.solution = solve::solve(self.files.iter().flat_map(|x| &x.constraints));

                for file in &mut self.files {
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
        let gdb_id = self.globals_db("Scriptrunner").unwrap();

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

            *self.unknown_uses.entry(name.clone()).or_default() += 1;
            // The key is folded, so the symbol keeps a spelling to show.
            self.globals.entry(name).or_insert_with(|| Symbol::Global(gdb_id, spelling));
        }

        for name in mem::replace(&mut self[file_id].unknowns, unknowns) {
            let uses = self.unknown_uses.get_mut(&name).expect("unknown name without uses");
            *uses -= 1;

            if *uses == 0 {
                self.unknown_uses.remove(&name);
                if matches!(self.globals.get(&name), Some(Symbol::Global(id, _)) if *id == gdb_id) {
                    self.globals.remove(&name);
                }
            }
        }
    }

    /// The file that a URI names, in whatever way the URI is spelled.
    pub fn find_file(&self, uri: &Uri) -> Option<FileId> {
        let key = FileKey::new(uri);
        Some(FileId(self.files.iter().position(|x| x.meta.key == key)?))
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
                file_id.0..file_id.0 + 1
            }
            _ => 0..self.files.len(),
        };

        let mut references = vec![];
        for file_id in files.map(FileId) {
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
        &self.files[index.0]
    }
}

impl IndexMut<FileId> for Database {
    fn index_mut(&mut self, index: FileId) -> &mut Self::Output {
        &mut self.files[index.0]
    }
}

impl Index<GlobalsDatabaseId> for Database {
    type Output = GlobalsDatabase;

    fn index(&self, index: GlobalsDatabaseId) -> &Self::Output {
        &self.globals_dbs[index.0]
    }
}

impl IndexMut<GlobalsDatabaseId> for Database {
    fn index_mut(&mut self, index: GlobalsDatabaseId) -> &mut Self::Output {
        &mut self.globals_dbs[index.0]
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
    pub type_diagnostics: Vec<infer::TypeDiagnostic>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileId(pub usize);

/// A command, and where it comes from.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Command {
    /// The name of the command, which its alias is another name of.
    pub name: String,
    /// What has the command: the game, xNVSE or a plugin.
    pub source: GlobalsDatabaseId,
    /// A plugin adds the command, which a load order might not have. The
    /// game and xNVSE have theirs in every one.
    pub is_plugin: bool,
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

pub trait Lookup {
    type DB;
    type Output;
    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output;
}

#[cfg(test)]
mod test {
    use super::*;
    use crate::hir::constraint::TyVar;

    fn add_doc(db: &mut Database, name: &str, text: &str) -> FileId {
        db.add_doc(TextDocumentItem {
            uri: Uri::parse(&format!("file://{name}")).unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        })
    }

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
        assert_eq!(db.files.len(), 1);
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

    #[test]
    fn a_script_gives_back_the_name_it_hid() {
        let mut db = Database::new();
        db.load_functions();
        let is_command =
            |db: &Database| matches!(db.globals.get("getself"), Some(Symbol::Global(..)));
        assert!(is_command(&db));

        // Typing `name GetSelfHelper` passes through `name GetSelf`.
        let file = add_doc(&mut db, "a", "name GetSelf");
        assert!(matches!(db.globals.get("getself"), Some(Symbol::Local(..))));

        db.update_doc_text(file, "name GetSelfHelper;".into());
        assert!(is_command(&db));
        assert!(matches!(db.globals.get("getselfhelper"), Some(Symbol::Local(..))));
    }

    #[test]
    fn a_command_keeps_where_it_comes_from() {
        let mut db = Database::new();
        db.load_functions();
        let from = |db: &Database, name: &str| {
            let command = &db.commands[name];
            (command.name.clone(), db[command.source].name.clone(), command.is_plugin)
        };
        assert_eq!(from(&db, "getself"), ("GetSelf".into(), "Base game".into(), false));
        // An alias is a name of its command, and an override is the command
        // that it is of.
        assert_eq!(from(&db, "r"), ("Rand".into(), "NVSE".into(), false));
        assert_eq!(from(&db, "typeof"), ("TypeOf".into(), "NVSE".into(), false));
        assert_eq!(from(&db, "getlsx"), ("GetLeftStickX".into(), "JIP LN NVSE".into(), true));

        // A script of the name hides the command from the scripts that call
        // it, and no command from the compiler.
        add_doc(&mut db, "a", "name GetSelf; fn () {}");
        assert_eq!(from(&db, "getself").1, "Base game");
    }

    #[test]
    fn a_command_for_an_opcode_without_one_has_the_name_it_is_registered_with() {
        let mut db = Database::new();
        db.load_functions();
        assert!(!db.commands.contains_key("emptycommand"));
        assert!(!db.globals.contains_key("emptycommand"));
        assert!(db.globals_dbs.values().all(|x| !x.fns.contains_key(NO_COMMAND)));

        // JIP LN NVSE has a command of this name for each of its opcodes that
        // have no other one, and it is a command like any other.
        let command = &db.commands["none"];
        assert_eq!((command.name.as_str(), command.is_plugin), ("NONE", true));
        assert_eq!(db[command.source].name, "JIP LN NVSE");
        assert!(
            matches!(db.globals.get("none"), Some(Symbol::Global(id, _)) if *id == command.source)
        );
    }

    #[test]
    fn a_form_is_found_under_a_command_of_its_name() {
        let mut db = Database::new();
        db.load_json();
        // An idle of the game, which a command has the name of.
        assert!(db.commands.contains_key("startcannibal"));
        assert!(db.has_form("StartCannibal") && db.has_form("startcannibal"));
        assert!(db.has_form("Player") && db.has_form("VNPCFollowers"));
        assert!(!db.has_form("GetSelf") && !db.has_form("NoSuchForm"));

        add_doc(&mut db, "a", "name MyScript; fn () { MyGlobal = 1; }");
        for _ in db.analyze_workspace() {}
        assert!(db.has_form("myscript"));
        // A name that is only used is one that nothing is known of.
        assert!(!db.has_form("MyGlobal"));
    }

    #[test]
    fn scripts_of_the_same_name_take_over_from_each_other() {
        let mut db = Database::new();
        let a = add_doc(&mut db, "a", "name foo; fn () {}");
        let b = add_doc(&mut db, "b", "name Foo; fn () {}");
        let owner = |db: &Database| match db.globals.get("foo") {
            Some(Symbol::Local(file_id, _)) => Some(*file_id),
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
    fn unknown_names_keep_a_spelling() {
        let mut db = Database::new();
        add_doc(&mut db, "a", "name a; fn () { MyGlobal = 1; myglobal = 2; }");
        for _ in db.analyze_workspace() {}

        let symbol = db.globals.get("myglobal");
        assert!(matches!(symbol, Some(Symbol::Global(_, name)) if name == "MyGlobal"));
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
