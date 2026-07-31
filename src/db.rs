use std::{
    collections::HashMap,
    ops::{Index, IndexMut},
    rc::Rc,
};

use la_arena::Arena;
use tower_lsp::lsp_types::{TextDocumentItem, Url};
mod script;

pub use script::*;
use ty::{Symbol, Type};

use crate::{
    ast::{self, AstNode},
    doc::{Doc, DocMeta},
    game_data::{FnData, FormData, GlobalsDatabase, GlobalsDatabaseId},
    hir::*,
    syntax_node::Node,
    tree_builder::parse_str,
};

#[derive(Debug)]
pub struct Database {
    pub files: Vec<FileData>,
    pub globals: HashMap<String, Symbol>,
    pub globals_dbs: Arena<GlobalsDatabase>,
    pub globals_db_name_map: HashMap<String, GlobalsDatabaseId>,
}

// TODO: remove
unsafe impl Send for Database {}
unsafe impl Sync for Database {}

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

    pub fn script_to_hir(&self, file_id: FileId, node: &ast::Script) -> Option<FileId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::Script(x) => Some(x),
            _ => None,
        }
    }

    pub fn item_to_hir(&self, file_id: FileId, node: &ast::Item) -> Option<ItemId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::Item(x) => Some(x),
            _ => None,
        }
    }

    pub fn stmt_to_hir(&self, file_id: FileId, node: &ast::Stmt) -> Option<StmtId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::Stmt(x) => Some(x),
            _ => None,
        }
    }

    pub fn expr_to_hir(&self, file_id: FileId, node: &ast::Expr) -> Option<ExprId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::Expr(x) => Some(x),
            _ => None,
        }
    }

    pub fn var_decl_to_hir(&self, file_id: FileId, node: ast::VarDecl) -> Option<VarDeclId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::VarDecl(x) => Some(x),
            _ => None,
        }
    }

    pub fn block_to_hir(&self, file_id: FileId, node: ast::BlockStmt) -> Option<BlockId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::Block(x) => Some(x),
            _ => None,
        }
    }

    pub fn name_to_hir(&self, file_id: FileId, node: ast::Name) -> Option<NameId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::Name(x) => Some(x),
            _ => None,
        }
    }

    pub fn str_shard_to_hir(&self, file_id: FileId, node: ast::StrShard) -> Option<StrShardId> {
        match self.syntax_to_hir(file_id, node.syntax().clone())? {
            HirNode::StrShard(x) => Some(x),
            _ => None,
        }
    }

    pub fn syntax_to_hir(&self, file_id: FileId, node: Rc<Node>) -> Option<HirNode> {
        if node.parent.is_none() {
            return Some(HirNode::Script(file_id));
        }

        self[file_id].script_db.syntax_to_hir(self, file_id, node)
    }

    pub fn resolve(&self, file_id: FileId, name_ref: &NameRef) -> Option<&Symbol> {
        let script_db = &self[file_id].script_db;
        name_ref
            .node
            .syntax()
            .clone()
            .ancestors()
            .find_map(|x| match self.syntax_to_hir(file_id, x)? {
                HirNode::Block(x) => x.lookup(script_db).sym_table.map.get(&name_ref.name),
                HirNode::Script(x) => self[x].hir.sym_table.map.get(&name_ref.name),
                _ => None,
            })
            .or_else(|| self.globals.get(&name_ref.name))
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

    pub fn add_doc(&mut self, doc: TextDocumentItem) -> Doc {
        if let Some(old_doc) = self.doc(&doc.uri) {
            self.update_doc_text(*old_doc, doc.text);

            return old_doc;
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

        Doc(file_id)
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
    }

    fn register_script_name(&mut self, file_id: FileId, hir: &Script, script_db: &ScriptDatabase) {
        if let Some(name) = &hir.name {
            self.globals.insert(name.lookup(script_db).name.clone(), Symbol::Local(file_id, *name));
        }
    }

    pub fn analyze_workspace(&mut self) -> impl Iterator<Item = (u8, usize, Doc)> + '_ {
        std::iter::from_coroutine(
            #[coroutine]
            move || {
                let file_count = self.files.len();

                let gdb = self.globals_db("Scriptrunner").unwrap();
                let mut globals_snapshot = self.globals_dbs[gdb.0].globals.clone();

                for i in 0..file_count {
                    let file_id = FileId(i);
                    if self[file_id].meta.modified {
                        self.analyze_file(file_id);
                    }
                    yield (0, file_count, Doc(file_id));
                }

                for pass in 1..=2u8 {
                    if self.globals_dbs[gdb.0].globals == globals_snapshot {
                        break;
                    }
                    globals_snapshot = self.globals_dbs[gdb.0].globals.clone();

                    for i in 0..file_count {
                        let file_id = FileId(i);
                        self.analyze_file(file_id);
                        yield (pass, file_count, Doc(file_id));
                    }
                }
            },
        )
    }

    fn analyze_file(&mut self, file_id: FileId) {
        let gdb = self.globals_db("Scriptrunner").unwrap();
        self.globals_dbs[gdb.0].drop_file(file_id);
        self.sync_scriptrunner_symbols();

        let result = infer::infer(self, gdb, file_id);
        result.apply(self, file_id);
        self[file_id].meta.modified = false;
    }

    pub fn sync_scriptrunner_symbols(&mut self) {
        let gdb = self.globals_db("Scriptrunner").unwrap();
        let current_names: Vec<String> = self.globals_dbs[gdb.0].globals.keys().cloned().collect();

        self.globals.retain(|_, sym| match sym {
            Symbol::Global(id, _) => *id != gdb,
            _ => true,
        });

        for name in current_names {
            self.globals.entry(name.clone()).or_insert_with(|| Symbol::Global(gdb, name));
        }
    }

    pub fn doc(&self, uri: &Url) -> Option<Doc> {
        Some(Doc(self.files.iter().enumerate().find(|(_, x)| x.meta.uri == *uri)?.0.into()))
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

// TODO: remove
unsafe impl Sync for FileData {}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct FileId(pub usize);

impl From<usize> for FileId {
    fn from(value: usize) -> Self {
        Self(value)
    }
}

pub trait Lookup {
    type DB;
    type Output;
    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output;
}
