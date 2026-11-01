use std::{
    collections::{HashMap, HashSet},
    ops::{Index, IndexMut},
    sync::Arc,
};

use la_arena::Arena;
use tower_lsp::lsp_types::{TextDocumentItem, Url};
mod script;

pub use script::*;
use ty::{Symbol, Type};

use crate::{
    doc::{Doc, DocMeta},
    game_data::{FnData, FormData, GlobalsDatabase, GlobalsDatabaseId},
    hir::*,
    tree_builder::parse_str,
};

#[derive(Debug)]
pub struct Database {
    pub files: Vec<FileData>,
    pub globals: HashMap<String, Symbol>,
    pub globals_dbs: Arena<GlobalsDatabase>,
    pub globals_db_name_map: HashMap<String, GlobalsDatabaseId>,
}

impl Database {
    pub fn new() -> Self {
        let mut this = Self {
            files: vec![],
            globals: HashMap::new(),
            globals_dbs: Arena::new(),
            globals_db_name_map: HashMap::new(),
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
                    self[db].add_global(edid.clone(), Type::form(f.into()));
                    self.globals.insert(edid.clone(), Symbol::Global(db, edid));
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

        macro_rules! load_fns {
            ($name:literal) => {
                let data = include_str!(concat!("../resources/functions/", $name, ".json"));
                let forms = serde_json::from_str::<Vec<FnData>>(data).unwrap();

                let db = self.add_globals_db($name);
                for f in forms {
                    let name = f.name.clone();
                    self[db].add_global(name.clone(), f.into());
                    self.globals.insert(name.clone(), Symbol::Global(db, name));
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
            self.globals.insert(name.lookup(script_db).name.clone(), Symbol::Local(file_id, *name));
        }
    }

    pub fn analyze_workspace(&mut self) -> impl Iterator<Item = (u8, usize, FileId)> + '_ {
        std::iter::from_coroutine(
            #[coroutine]
            move || {
                let file_count = self.files.len();

                let gdb_id = self.globals_db("Scriptrunner").unwrap();
                let mut globals_snapshot = self[gdb_id].file_inferred.clone();

                for i in 0..file_count {
                    let file_id = FileId(i);
                    if self[file_id].meta.modified {
                        self.analyze_file(file_id);
                    }
                    yield (0, file_count, file_id);
                }

                for pass in 1..=2u8 {
                    let gdb = &self[gdb_id];
                    if gdb.file_inferred == globals_snapshot {
                        break;
                    }
                    globals_snapshot = gdb.file_inferred.clone();

                    for i in 0..file_count {
                        let file_id = FileId(i);
                        self.analyze_file(file_id);
                        yield (pass, file_count, file_id);
                    }
                }
            },
        )
    }

    fn analyze_file(&mut self, file_id: FileId) {
        let gdb_id = self.globals_db("Scriptrunner").unwrap();
        self[gdb_id].drop_file(file_id);
        self.sync_scriptrunner_symbols();

        let result = infer::infer(&self.doc(file_id), gdb_id);
        result.apply(self, file_id);
        self[file_id].meta.modified = false;
    }

    pub fn sync_scriptrunner_symbols(&mut self) {
        let gdb_id = self.globals_db("Scriptrunner").unwrap();
        let gdb = &self[gdb_id];

        let current_names = gdb
            .base
            .keys()
            .cloned()
            .chain(gdb.file_inferred.keys().cloned())
            .collect::<HashSet<_>>();

        self.globals.retain(|_, sym| match sym {
            Symbol::Global(id, _) => *id != gdb_id,
            _ => true,
        });

        for name in current_names {
            self.globals.entry(name.clone()).or_insert_with(|| Symbol::Global(gdb_id, name));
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
    pub types: HashMap<ExprId, Type>,
    pub name_types: HashMap<NameId, Type>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileId(pub usize);

pub trait Lookup {
    type DB;
    type Output;
    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output;
}
