use std::ops::{BitAnd, BitAndAssign, BitOr, BitOrAssign, Sub, SubAssign};

use la_arena::Idx;
use serde::{Deserialize, Serialize};
use strum::VariantArray;

use crate::hir::{
    decl::{DeclSource, FnDecl, FnDeclRef},
    ty::{FunctionSignature, Param, Ty},
};

/// What declares global names: the game, xNVSE, or a file of a plugin, which
/// has either commands or forms.
#[derive(Debug)]
pub struct Source {
    pub name: String,
    /// A load order might be without it, and without what it declares. The
    /// commands of the game and of xNVSE are in every one.
    pub is_plugin: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct SourceId(pub Idx<Source>);

/// A command, which its alias is another name of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Command {
    /// What a call of the command is checked against. An override is the
    /// declaration of the command that it is of, and leaves it where it is
    /// from.
    pub decl: FnDeclRef,
    pub source: SourceId,
    pub returns: Returns,
}

/// What a command is registered to return, which is what NVSE's compiler
/// takes a call of it for, whatever the call evaluates to. The commands that
/// come with the server have what their plugins register, all of them.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Returns {
    Number,
    Form,
    String,
    Array,
    /// Anything, as far as the compiler knows.
    Ambiguous,
}

impl From<&TypeName> for Returns {
    fn from(value: &TypeName) -> Self {
        match value {
            TypeName::Float | TypeName::OneOrZero => Self::Number,
            TypeName::Form => Self::Form,
            TypeName::String => Self::String,
            TypeName::Array => Self::Array,
            _ => Self::Ambiguous,
        }
    }
}

/// A form of the game or a plugin, by its editor ID.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Form {
    pub name: String,
    pub ty: Ty,
    pub source: SourceId,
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

impl From<FnData> for FnDecl {
    fn from(value: FnData) -> Self {
        // The format string commands, and the old string commands that take
        // string IDs, are the only ones that accept strings as numbers.
        let strings_as_numbers = value.params.len() >= 20 || value.name.starts_with("sv_");
        let params = value
            .params
            .into_iter()
            .map(|x| {
                let ty = Ty::from(x.r#type);
                let ty = if strings_as_numbers && ty == Ty::number() {
                    ty.union(&Ty::string())
                } else {
                    ty
                };
                Param { ty, optional: x.optional }
            })
            .collect();
        let mut decl = FnDecl {
            name: value.name,
            sig: FunctionSignature {
                generics: vec![],
                params,
                rest: None,
                ret: value.ret_type.return_ty(),
            },
            source: DeclSource::Bundled,
            receiver: value.req_ref.then_some(Ty::forms(form_sets::REFERENCE)),
            callee: None,
            guard: None,
        };
        decl.apply_tables();
        decl
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct FnParamData {
    r#type: TypeName,
    name: Option<String>,
    optional: bool,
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

impl TypeName {
    /// The type a function with this return type evaluates to. `Float` is
    /// NVSE's default return type, which functions also use to return a
    /// form as its ID.
    fn return_ty(self) -> Ty {
        match self {
            Self::Float => Ty::number().union(&Ty::ref_()),
            x => x.into(),
        }
    }
}

impl From<TypeName> for Ty {
    fn from(value: TypeName) -> Self {
        use self::FormType as FT;

        match value {
            TypeName::Ambiguous | TypeName::AnyType => Ty::Any,
            TypeName::Array => Ty::any_array(),
            TypeName::ArrayIndex | TypeName::StringOrNumber => Ty::number().union(&Ty::string()),
            TypeName::Double
            | TypeName::Float
            | TypeName::Integer
            | TypeName::Number
            | TypeName::QuestStage => Ty::number(),
            TypeName::Bool | TypeName::OneOrZero => Ty::bool_(),
            TypeName::MapMarker | TypeName::ObjectRef => Ty::forms(form_sets::REFERENCE),
            TypeName::Object => Ty::forms(form_sets::BASE_OBJECT),
            TypeName::ObjectID => {
                Ty::forms(form_sets::BASE_OBJECT | FormSet::from_arr(&[FT::FLST]))
            }
            TypeName::Owner => Ty::forms(FormSet::from_arr(&[FT::FACT, FT::NPC_])),
            TypeName::String | TypeName::StringVar => Ty::string(),
            TypeName::ScriptVar
            | TypeName::Unk2E
            | TypeName::Unknown
            | TypeName::Variable
            | TypeName::VariableName => Ty::Any,
            TypeName::Pair => Ty::pair(Ty::Any, Ty::Any),
            TypeName::Slice => Ty::Any,
            TypeName::ActorValue
            | TypeName::Alignment
            | TypeName::AnimationGroup
            | TypeName::Axis
            | TypeName::CrimeType
            | TypeName::CriticalStage
            | TypeName::EquipType
            | TypeName::FormType
            | TypeName::MagicEffect
            | TypeName::MiscStat
            | TypeName::Sex => Ty::Any,

            TypeName::AIPackage => Ty::form(FT::PACK),
            TypeName::Actor => Ty::forms(form_sets::ACTOR),
            TypeName::ActorBase => Ty::forms(form_sets::ACTOR_BASE),
            TypeName::AnyForm | TypeName::Form | TypeName::NonFormList => Ty::ref_(),
            TypeName::CaravanDeck => Ty::form(FT::CDCK),
            TypeName::Casino => Ty::form(FT::CSNO),
            TypeName::Cell => Ty::form(FT::CELL),
            TypeName::Challenge => Ty::form(FT::CHAL),
            TypeName::Class => Ty::form(FT::CLAS),
            TypeName::CombatStyle => Ty::form(FT::CSTY),
            TypeName::Container => Ty::forms(form_sets::REFERENCE | FormSet::from_arr(&[FT::CONT])),
            TypeName::EffectShader => Ty::form(FT::EFSH),
            TypeName::EncounterZone => Ty::form(FT::ECZN),
            TypeName::Faction => Ty::form(FT::FACT),
            TypeName::FormList => Ty::form(FT::FLST),
            TypeName::Furniture => Ty::forms(FormSet::from_arr(&[FT::FURN, FT::FLST])),
            TypeName::Global => Ty::form(FT::GLOB),
            TypeName::IdleForm => Ty::form(FT::IDLE),
            TypeName::ImageSpace => Ty::form(FT::IMGS),
            TypeName::ImageSpaceModifier => Ty::form(FT::IMAD),
            TypeName::InvObjectOrFormList => {
                Ty::forms(form_sets::INVENTORY_ITEM | FormSet::from_arr(&[FT::FLST]))
            }
            TypeName::LeveledChar => Ty::form(FT::LVLN),
            TypeName::LeveledCreature => Ty::form(FT::LVLC),
            TypeName::LeveledItem => Ty::form(FT::LVLI),
            TypeName::LeveledOrBaseChar => Ty::forms(FormSet::from_arr(&[FT::NPC_, FT::LVLN])),
            TypeName::LeveledOrBaseCreature => Ty::forms(FormSet::from_arr(&[FT::CREA, FT::LVLC])),
            TypeName::MagicItem => Ty::forms(form_sets::MAGIC_ITEM),
            TypeName::Message => Ty::form(FT::MESG),
            TypeName::NPC => Ty::form(FT::NPC_),
            TypeName::Note => Ty::form(FT::NOTE),
            TypeName::Perk => Ty::form(FT::PERK),
            TypeName::Quest => Ty::form(FT::QUST),
            TypeName::Race => Ty::form(FT::RACE),
            TypeName::Region => Ty::form(FT::REGN),
            TypeName::Reputation => Ty::form(FT::REPU),
            TypeName::Sound => Ty::form(FT::SOUN),
            TypeName::SoundFile => Ty::form(FT::MUSC),
            TypeName::SpellItem => Ty::forms(FormSet::from_arr(&[FT::SPEL, FT::BOOK])),
            TypeName::Topic => Ty::form(FT::DIAL),
            TypeName::WeatherID => Ty::form(FT::WTHR),
            TypeName::WorldSpace => Ty::form(FT::WRLD),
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

#[allow(clippy::upper_case_acronyms, dead_code)]
#[derive(
    Debug,
    Clone,
    Copy,
    PartialEq,
    Eq,
    PartialOrd,
    Ord,
    Hash,
    Serialize,
    Deserialize,
    strum::VariantArray,
    strum::IntoStaticStr,
)]
pub enum FormType {
    ACHR,
    ACRE,
    ACTI,
    ADDN,
    ALCH,
    ALOC,
    AMEF,
    AMMO,
    ANIO,
    ARMA,
    ARMO,
    ASPC,
    AVIF,
    BOOK,
    BPTD,
    CAMS,
    CCRD,
    CDCK,
    CELL,
    CHAL,
    CHIP,
    CLAS,
    CLMT,
    CMNY,
    CONT,
    CPTH,
    CREA,
    CSNO,
    CSTY,
    DEBR,
    DEHY,
    DIAL,
    DOBJ,
    DOOR,
    ECZN,
    EFSH,
    ENCH,
    EXPL,
    EYES,
    FACT,
    FLST,
    FURN,
    GLOB,
    GMST,
    GRAS,
    HAIR,
    HDPT,
    HUNG,
    IDLE,
    IDLM,
    IMAD,
    IMGS,
    IMOD,
    INFO,
    INGR,
    IPCT,
    IPDS,
    KEYM,
    LGTM,
    LIGH,
    LSCR,
    LSCT,
    LTEX,
    LVLC,
    LVLI,
    LVLN,
    MESG,
    MGEF,
    MICN,
    MISC,
    MSET,
    MSTT,
    MUSC,
    NAVM,
    NOTE,
    NPC_,
    PACK,
    PBEA,
    PCBE,
    PERK,
    PFLA,
    PGRE,
    PLYR,
    PMIS,
    PROJ,
    PWAT,
    QUST,
    RACE,
    RADS,
    RCCT,
    RCPE,
    REFR,
    REGN,
    REPU,
    RGDL,
    SCOL,
    SCPT,
    SLPD,
    SOUN,
    SPEL,
    STAT,
    TACT,
    TERM,
    TREE,
    TXST,
    VTYP,
    WATR,
    WEAP,
    WRLD,
    WTHR,
}

impl FormType {
    pub fn class_name(&self) -> &'static str {
        self.into()
    }
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FormSet(u128);

impl FormSet {
    pub const ALL: Self = Self(u128::MAX >> (u128::BITS as usize - FormType::VARIANTS.len()));

    pub const fn from_arr(types: &[FormType]) -> Self {
        let mut bits = 0;
        let mut i = 0;

        while i < types.len() {
            bits |= 1 << types[i] as u32;
            i += 1;
        }

        Self(bits)
    }

    pub fn is_empty(self) -> bool {
        self.0 == 0
    }

    pub fn contains(self, form: FormType) -> bool {
        self.0 & (1 << form as u32) != 0
    }

    pub fn is_subset(self, other: Self) -> bool {
        (self - other).is_empty()
    }

    /// Display names, using the fewest named classes that cover the set.
    pub fn names(self) -> Vec<String> {
        let mut names = vec![];
        let mut rest = self;

        for (name, set) in FORM_CLASSES {
            if !rest.is_empty() && set.is_subset(rest) {
                names.push(name.to_string());
                rest -= *set;
            }
        }

        names.extend(
            FormType::VARIANTS
                .iter()
                .filter(|x| rest.contains(**x))
                .map(|x| x.class_name().to_string()),
        );

        names
    }

    /// The smallest named class containing the whole set.
    pub fn ancestor(self) -> &'static str {
        FORM_CLASSES.iter().rev().find(|x| self.is_subset(x.1)).map_or("ref", |x| x.0)
    }
}

const impl BitOr for FormSet {
    type Output = Self;

    fn bitor(self, rhs: Self) -> Self {
        Self(self.0 | rhs.0)
    }
}

const impl BitOrAssign for FormSet {
    fn bitor_assign(&mut self, rhs: Self) {
        self.0 |= rhs.0
    }
}

const impl BitAnd for FormSet {
    type Output = Self;

    fn bitand(self, rhs: Self) -> Self {
        Self(self.0 & rhs.0)
    }
}

const impl BitAndAssign for FormSet {
    fn bitand_assign(&mut self, rhs: Self) {
        self.0 &= rhs.0
    }
}

const impl Sub for FormSet {
    type Output = Self;

    fn sub(self, rhs: Self) -> Self {
        Self(self.0 & !rhs.0)
    }
}

const impl SubAssign for FormSet {
    fn sub_assign(&mut self, rhs: Self) {
        self.0 &= !rhs.0;
    }
}

pub mod form_sets {
    use super::{FormSet, FormType as FT};

    pub const ACTOR: FormSet = FormSet::from_arr(&[FT::ACHR, FT::ACRE]);

    pub const PROJECTILE_REF: FormSet =
        FormSet::from_arr(&[FT::PGRE, FT::PMIS, FT::PBEA, FT::PFLA, FT::PCBE]);

    pub const REFERENCE: FormSet = FormSet::from_arr(&[FT::REFR]) | ACTOR | PROJECTILE_REF;

    pub const ACTOR_BASE: FormSet = FormSet::from_arr(&[FT::NPC_, FT::CREA]);

    pub const LEVELED_ACTOR: FormSet = FormSet::from_arr(&[FT::LVLN, FT::LVLC]);

    pub const MAGIC_ITEM: FormSet = FormSet::from_arr(&[FT::SPEL, FT::ENCH, FT::ALCH, FT::INGR]);

    pub const INVENTORY_ITEM: FormSet = FormSet::from_arr(&[
        FT::ALCH,
        FT::AMMO,
        FT::ARMA,
        FT::ARMO,
        FT::BOOK,
        FT::CCRD,
        FT::CHIP,
        FT::CMNY,
        FT::IMOD,
        FT::INGR,
        FT::KEYM,
        FT::LIGH,
        FT::LVLI,
        FT::MISC,
        FT::NOTE,
        FT::WEAP,
    ]);

    pub const BASE_OBJECT: FormSet = INVENTORY_ITEM
        | ACTOR_BASE
        | LEVELED_ACTOR
        | FormSet::from_arr(&[
            FT::ACTI,
            FT::ADDN,
            FT::CONT,
            FT::DOOR,
            FT::EXPL,
            FT::FURN,
            FT::GRAS,
            FT::IDLM,
            FT::MSTT,
            FT::PROJ,
            FT::PWAT,
            FT::SCOL,
            FT::STAT,
            FT::TACT,
            FT::TERM,
            FT::TREE,
        ]);
}

const FORM_CLASSES: &[(&str, FormSet)] = &[
    ("ref", FormSet::ALL),
    ("BaseObject", form_sets::BASE_OBJECT),
    ("InventoryItem", form_sets::INVENTORY_ITEM),
    ("Reference", form_sets::REFERENCE),
    ("ProjectileRef", form_sets::PROJECTILE_REF),
    ("MagicItem", form_sets::MAGIC_ITEM),
    ("Actor", form_sets::ACTOR),
    ("ActorBase", form_sets::ACTOR_BASE),
    ("LeveledActor", form_sets::LEVELED_ACTOR),
];
