use std::{
    collections::{HashMap, HashSet},
    mem,
    ops::{Index, IndexMut},
    sync::Arc,
};

use la_arena::Arena;
use tower_lsp::lsp_types::{TextDocumentItem, Url};
mod script;

use constraint::{Constraint, ExprTy};
pub use script::*;
use solve::Solution;
use ty::{Symbol, Ty};

use crate::{
    doc::{Doc, DocMeta},
    game_data::{FnData, FormData, FormType, GlobalsDatabase, GlobalsDatabaseId},
    hir::*,
    tree_builder::parse_str,
};

#[derive(Debug)]
pub struct Database {
    pub files: Vec<FileData>,
    pub globals: HashMap<String, Symbol>,
    pub globals_dbs: Arena<GlobalsDatabase>,
    pub globals_db_name_map: HashMap<String, GlobalsDatabaseId>,
    unknown_uses: HashMap<String, usize>,
    pub solution: Solution,
}

impl Database {
    pub fn new() -> Self {
        let mut this = Self {
            files: vec![],
            globals: HashMap::new(),
            globals_dbs: Arena::new(),
            globals_db_name_map: HashMap::new(),
            unknown_uses: HashMap::new(),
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

                let db = self.add_globals_db($name);
                for f in forms {
                    let edid = f.edid.clone();
                    self[db].add_global(edid.clone(), form_ty(f.type_));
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
        macro_rules! load_fns {
            ($name:literal) => {
                let data = include_str!(concat!("../resources/functions/", $name, ".json"));
                let forms = serde_json::from_str::<Vec<FnData>>(data).unwrap();

                let db = self.add_globals_db($name);
                for f in forms {
                    let name = f.name.clone();
                    if let Some(alias) = &f.alias {
                        self.globals.insert(fold_name(alias), Symbol::Global(db, name.clone()));
                    }
                    self[db].add_fn(f.into());
                    self.globals.insert(fold_name(&name), Symbol::Global(db, name));
                }
            };
        }

        load_fns!("Base game");
        load_fns!("JIP LN NVSE");
        load_fns!("JohnnyGuitarNVSE");
        load_fns!("kNVSE");
        load_fns!("lStewieAl's Tweaks");
        load_fns!("MCM Extensions");
        load_fns!("NVSE");
        load_fns!("ShowOffNVSE Plugin");
        load_fns!("ttw_nvse");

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
    }

    #[cfg(test)]
    pub fn add_test_fn(&mut self, db: GlobalsDatabaseId, decl: decl::FnDecl) {
        let name = decl.name.clone();
        self[db].add_fn(decl);
        self.globals.insert(fold_name(&name), Symbol::Global(db, name));
    }

    pub fn add_doc(&mut self, doc: TextDocumentItem) -> FileId {
        if let Some(old_file_id) = self.find_file(&doc.uri) {
            self.update_doc_text(old_file_id, doc.text);

            return old_file_id;
        }
        let TextDocumentItem { uri, language_id, version, text } = doc;

        let mut meta = DocMeta::new(uri, language_id);
        meta.version = version;

        let (root, diagnostics) = parse_str(&text);
        meta.diagnostics = diagnostics;

        let file_id = FileId(self.files.len());

        let (hir, script_db) = lower::lower(&text, file_id, root);
        self.register_script_name(file_id, &hir, &script_db);

        let file_data = FileData {
            meta,
            text: text.into_boxed_str(),
            hir,
            script_db,
            types: HashMap::new(),
            name_types: HashMap::new(),
            constraints: vec![],
            unknowns: HashSet::new(),
        };
        self.files.push(file_data);
        self.index_syntax(file_id);

        file_id
    }

    pub fn add_globals_db(&mut self, name: &str) -> GlobalsDatabaseId {
        let db = GlobalsDatabaseId(self.globals_dbs.alloc(GlobalsDatabase::new(name.into())));
        self.globals_db_name_map.insert(name.into(), db);
        db
    }

    pub fn globals_db(&self, name: &str) -> Option<GlobalsDatabaseId> {
        self.globals_db_name_map.get(name).copied()
    }

    pub fn update_doc_text(&mut self, file_id: FileId, new_text: String) {
        let (root, diagnostics) = parse_str(&new_text);

        let (hir, script_db) = lower::lower(&new_text, file_id, root);
        self.register_script_name(file_id, &hir, &script_db);

        self[file_id].meta.diagnostics = diagnostics;
        self[file_id].meta.modified = true;
        self[file_id].text = new_text.into_boxed_str();
        self[file_id].hir = hir;
        self[file_id].script_db = script_db;
        self[file_id].types.clear();
        self[file_id].name_types.clear();

        self.index_syntax(file_id);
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

    fn register_script_name(&mut self, file_id: FileId, hir: &Script, script_db: &ScriptDatabase) {
        if let Some(name) = &hir.name {
            self.globals
                .insert(fold_name(&name.lookup(script_db).name), Symbol::Local(file_id, *name));
        }
    }

    pub fn analyze_workspace(&mut self) -> impl Iterator<Item = (usize, FileId)> + '_ {
        gen {
            let file_count = self.files.len();
            let mut changed = false;

            for i in 0..file_count {
                let file_id = FileId(i);
                if self[file_id].meta.modified {
                    self.analyze_file(file_id);
                    changed = true;
                }

                yield (file_count, file_id);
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

    pub fn find_file(&self, uri: &Url) -> Option<FileId> {
        Some(FileId(self.files.iter().enumerate().find(|(_, x)| x.meta.uri == *uri)?.0))
    }

    pub fn doc(&self, file_id: FileId) -> Doc<'_> {
        Doc { file_id, db: self }
    }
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
    pub hir: Script,
    pub script_db: ScriptDatabase,
    pub types: HashMap<ExprId, ExprTy>,
    pub name_types: HashMap<NameId, Ty>,
    pub constraints: Vec<Constraint>,
    pub unknowns: HashSet<String>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileId(pub usize);

/// The key of a global name. Commands, forms and scripts are case-insensitive,
/// unlike variables.
pub fn fold_name(name: &str) -> String {
    name.to_ascii_lowercase()
}

fn form_ty(form: FormType) -> Ty {
    match form {
        // Global variables read as their value.
        FormType::GLOB => Ty::form(form).union(&Ty::number()),
        _ => Ty::form(form),
    }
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
            uri: Url::parse(&format!("file://{name}")).unwrap(),
            language_id: "NVSEScript".into(),
            version: 0,
            text: text.into(),
        })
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
