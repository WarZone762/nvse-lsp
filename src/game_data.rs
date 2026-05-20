use std::{collections::HashMap, fmt::Display};

use la_arena::Idx;
use serde::{Deserialize, Serialize};

use crate::{
    db::{Database, FileId, Lookup},
    hir::ty::{FunctionSignature, Type},
};

#[derive(Debug)]
pub struct GlobalsDatabase {
    pub name: String,
    pub globals: HashMap<String, Type>,
    base_globals: HashMap<String, Type>,
    file_globals: HashMap<FileId, HashMap<String, Type>>,
}

impl GlobalsDatabase {
    pub fn new(name: String) -> Self {
        Self {
            name,
            globals: HashMap::new(),
            base_globals: HashMap::new(),
            file_globals: HashMap::new(),
        }
    }

    pub fn add_global(&mut self, name: String, ty: Type) {
        self.base_globals.insert(name.clone(), ty.clone());
        self.globals.insert(name, ty);
    }

    pub fn set_file_globals(&mut self, file_id: FileId, contributions: HashMap<String, Type>) {
        self.file_globals.insert(file_id, contributions);
        self.rebuild_merged();
    }

    pub fn drop_file(&mut self, file_id: FileId) {
        if self.file_globals.remove(&file_id).is_some() {
            self.rebuild_merged();
        }
    }

    fn rebuild_merged(&mut self) {
        self.globals = self.base_globals.clone();
        for file_map in self.file_globals.values() {
            for (name, ty) in file_map {
                let merged = if let Some(existing) = self.globals.get(name) {
                    existing.union(ty)
                } else {
                    ty.clone()
                };
                self.globals.insert(name.clone(), merged);
            }
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct GlobalsDatabaseId(pub Idx<GlobalsDatabase>);

impl Lookup for GlobalsDatabaseId {
    type DB = Database;
    type Output = GlobalsDatabase;

    fn lookup<'a>(&self, db: &'a Self::DB) -> &'a Self::Output {
        &db.globals_dbs[self.0]
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Form {
    Quest { script: Option<String> },
    Any,
    Other(FormType),
}

impl Form {
    pub fn class_name(&self) -> &'static str {
        match self {
            Form::Quest { .. } => "Quest",
            Form::Any => "Form",
            Form::Other(ft) => ft.class_name(),
        }
    }
}

impl Display for Form {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Form::Quest { script, .. } => {
                if let Some(script) = script {
                    write!(f, "Quest({script})")
                } else {
                    write!(f, "Quest")
                }
            }
            Form::Any => write!(f, "Any Form"),
            Form::Other(x) => write!(f, "{x:?}"),
        }
    }
}

impl From<FormData> for Form {
    fn from(value: FormData) -> Self {
        match value.type_ {
            FormType::QUST => Self::Quest { script: value.script },
            _ => Self::Other(value.type_),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct FnData {
    pub name: String,
    pub alias: Option<String>,
    pub params: Vec<FnParamData>,
    pub ret_type: TypeName,
    pub opcode: u32,
    pub is_cond_func: bool,
    pub req_ref: bool,
    pub desc: Option<String>,
}

impl From<FnData> for Type {
    fn from(value: FnData) -> Self {
        Type::Function(Box::new(FunctionSignature {
            ret: Type::from(value.ret_type),
            params: value.params.into_iter().map(Type::from).collect(),
        }))
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FnParamData {
    r#type: TypeName,
    name: Option<String>,
    optional: bool,
}

impl From<FnParamData> for Type {
    fn from(value: FnParamData) -> Self {
        let ty = Type::from(value.r#type);
        if value.optional { Type::Union(vec![ty, Type::void()]) } else { ty }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum TypeName {
    AIPackage,
    Actor,
    ActorBase,
    ActorValue,
    Alignment,
    Ambiguous,
    AnimationGroup,
    AnyForm,
    AnyType,
    Array,
    #[serde(rename = "Array index")]
    ArrayIndex,
    Axis,
    Bool,
    CaravanDeck,
    Casino,
    Cell,
    Challenge,
    Class,
    CombatStyle,
    Container,
    CrimeType,
    CriticalStage,
    Double,
    EffectShader,
    EncounterZone,
    EquipType,
    Faction,
    Float,
    Form,
    FormList,
    FormType,
    Furniture,
    Global,
    IdleForm,
    ImageSpace,
    ImageSpaceModifier,
    Integer,
    InvObjectOrFormList,
    LeveledChar,
    LeveledCreature,
    LeveledItem,
    LeveledOrBaseChar,
    LeveledOrBaseCreature,
    MagicEffect,
    MagicItem,
    MapMarker,
    Message,
    MiscStat,
    #[allow(clippy::upper_case_acronyms)]
    NPC,
    NonFormList,
    Note,
    Number,
    Object,
    ObjectID,
    ObjectRef,
    #[serde(rename = "1/0")]
    OneOrZero,
    Owner,
    Pair,
    Perk,
    Quest,
    QuestStage,
    Race,
    Region,
    Reputation,
    ScriptVar,
    Sex,
    Slice,
    Sound,
    SoundFile,
    SpellItem,
    String,
    StringOrNumber,
    StringVar,
    Topic,
    #[serde(rename = "unk2E")]
    Unk2E,
    #[serde(rename = "<unknown>")]
    Unknown,
    Variable,
    VariableName,
    WeatherID,
    WorldSpace,
}

impl From<TypeName> for Type {
    fn from(value: TypeName) -> Self {
        match value {
            TypeName::Ambiguous | TypeName::AnyType => Type::Any,
            TypeName::Array => Type::map(Type::Any, Type::Any),
            TypeName::ArrayIndex
            | TypeName::Double
            | TypeName::Float
            | TypeName::Integer
            | TypeName::Number
            | TypeName::QuestStage => Type::number(),
            TypeName::Bool | TypeName::OneOrZero => Type::bool_(),
            TypeName::MapMarker
            | TypeName::Object
            | TypeName::ObjectID
            | TypeName::ObjectRef
            | TypeName::Owner => Type::ref_(),
            TypeName::String | TypeName::StringVar => Type::string(),
            TypeName::StringOrNumber => Type::Union(vec![Type::string(), Type::number()]),
            TypeName::ScriptVar
            | TypeName::Unk2E
            | TypeName::Unknown
            | TypeName::Variable
            | TypeName::VariableName => Type::Any,
            TypeName::Slice | TypeName::Pair => Type::Any,
            TypeName::ActorValue
            | TypeName::Alignment
            | TypeName::AnimationGroup
            | TypeName::Axis
            | TypeName::CrimeType
            | TypeName::CriticalStage
            | TypeName::EquipType
            | TypeName::FormType
            | TypeName::MiscStat
            | TypeName::Sex => Type::Any,

            TypeName::AIPackage => Type::form(Form::Other(self::FormType::PACK)),
            TypeName::Actor => Type::form(Form::Other(self::FormType::ACHR)),
            TypeName::ActorBase => Type::form(Form::Other(self::FormType::ACHR)),
            TypeName::AnyForm => Type::form(Form::Any),
            TypeName::CaravanDeck => Type::form(Form::Other(self::FormType::CDCK)),
            TypeName::Casino => Type::form(Form::Other(self::FormType::CSNO)),
            TypeName::Cell => Type::form(Form::Other(self::FormType::CELL)),
            TypeName::Challenge => Type::form(Form::Other(self::FormType::CHAL)),
            TypeName::Class => Type::form(Form::Other(self::FormType::CLAS)),
            TypeName::CombatStyle => Type::form(Form::Other(self::FormType::CSTY)),
            TypeName::Container => Type::form(Form::Other(self::FormType::CONT)),
            TypeName::EffectShader => Type::form(Form::Other(self::FormType::EFSH)),
            TypeName::EncounterZone => Type::form(Form::Other(self::FormType::ECZN)),
            TypeName::Faction => Type::form(Form::Other(self::FormType::FACT)),
            TypeName::Form => Type::form(Form::Any),
            TypeName::FormList => Type::form(Form::Other(self::FormType::FLST)),
            TypeName::Furniture => Type::form(Form::Other(self::FormType::FURN)),
            TypeName::Global => Type::form(Form::Other(self::FormType::GLOB)),
            TypeName::IdleForm => Type::form(Form::Other(self::FormType::IDLE)),
            TypeName::ImageSpace => Type::form(Form::Other(self::FormType::IMGS)),
            TypeName::ImageSpaceModifier => Type::form(Form::Other(self::FormType::IMAD)),
            TypeName::InvObjectOrFormList => Type::Union(vec![
                Type::form(Form::Other(self::FormType::ALCH)),
                Type::form(Form::Other(self::FormType::AMMO)),
                Type::form(Form::Other(self::FormType::ARMO)),
                Type::form(Form::Other(self::FormType::BOOK)),
                Type::form(Form::Other(self::FormType::CCRD)),
                Type::form(Form::Other(self::FormType::CHIP)),
                Type::form(Form::Other(self::FormType::CMNY)),
                Type::form(Form::Other(self::FormType::FLST)),
                Type::form(Form::Other(self::FormType::IMOD)),
                Type::form(Form::Other(self::FormType::KEYM)),
                Type::form(Form::Other(self::FormType::MISC)),
                Type::form(Form::Other(self::FormType::WEAP)),
            ]),
            TypeName::LeveledChar => Type::form(Form::Other(self::FormType::LVLN)),
            TypeName::LeveledCreature => Type::form(Form::Other(self::FormType::LVLC)),
            TypeName::LeveledItem => Type::form(Form::Other(self::FormType::LVLI)),
            TypeName::LeveledOrBaseChar => Type::Union(vec![
                Type::form(Form::Other(self::FormType::ACHR)),
                Type::form(Form::Other(self::FormType::LVLN)),
            ]),
            TypeName::LeveledOrBaseCreature => Type::Union(vec![
                Type::form(Form::Other(self::FormType::ACRE)),
                Type::form(Form::Other(self::FormType::LVLC)),
            ]),
            TypeName::MagicEffect => Type::form(Form::Other(self::FormType::MGEF)),
            TypeName::MagicItem => Type::form(Form::Other(self::FormType::ENCH)),
            TypeName::Message => Type::form(Form::Other(self::FormType::MESG)),
            TypeName::NPC => Type::form(Form::Other(self::FormType::NPC_)),
            TypeName::NonFormList => Type::form(Form::Any),
            TypeName::Note => Type::form(Form::Other(self::FormType::NOTE)),
            TypeName::Perk => Type::form(Form::Other(self::FormType::PERK)),
            TypeName::Quest => Type::form(Form::Quest { script: None }),
            TypeName::Race => Type::form(Form::Other(self::FormType::RACE)),
            TypeName::Region => Type::form(Form::Other(self::FormType::REGN)),
            TypeName::Reputation => Type::form(Form::Other(self::FormType::REPU)),
            TypeName::Sound => Type::form(Form::Other(self::FormType::SOUN)),
            TypeName::SoundFile => Type::form(Form::Other(self::FormType::MUSC)),
            TypeName::SpellItem => Type::form(Form::Other(self::FormType::SPEL)),
            TypeName::Topic => Type::form(Form::Other(self::FormType::DIAL)),
            TypeName::WeatherID => Type::form(Form::Other(self::FormType::WTHR)),
            TypeName::WorldSpace => Type::form(Form::Other(self::FormType::WRLD)),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FormData {
    #[serde(rename = "type")]
    pub type_: FormType,
    pub edid: String,
    pub script: Option<String>,
}

macro_rules! form_type_enum {
    ($($variant:ident),* $(,)?) => {
        #[allow(clippy::upper_case_acronyms, dead_code)]
        #[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Serialize, Deserialize)]
        pub enum FormType { $($variant),* }

        impl FormType {
            pub fn class_name(&self) -> &'static str {
                match self {
                    $(FormType::$variant => stringify!($variant),)*
                }
            }
        }
    }
}

form_type_enum!(
    ACHR, ACRE, ACTI, ADDN, ALCH, ALOC, AMEF, AMMO, ANIO, ARMA, ARMO, ASPC, AVIF, BOOK, BPTD, CAMS,
    CCRD, CDCK, CELL, CHAL, CHIP, CLAS, CLMT, CMNY, CONT, CPTH, CREA, CSNO, CSTY, DEBR, DEHY, DIAL,
    DOBJ, DOOR, ECZN, EFSH, ENCH, EXPL, EYES, FACT, FLST, FURN, GLOB, GMST, GRAS, HAIR, HDPT, HUNG,
    IDLE, IDLM, IMAD, IMGS, IMOD, INGR, IPCT, IPDS, KEYM, LGTM, LIGH, LSCR, LSCT, LTEX, LVLC, LVLI,
    LVLN, MESG, MGEF, MICN, MISC, MSET, MSTT, MUSC, NAVM, NOTE, NPC_, PACK, PERK, PGRE, PLYR, PROJ,
    PWAT, QUST, RACE, RADS, RCCT, RCPE, REFR, REGN, REPU, RGDL, SCOL, SCPT, SLPD, SOUN, SPEL, STAT,
    TACT, TERM, TREE, TXST, VTYP, WATR, WEAP, WRLD, WTHR,
);
