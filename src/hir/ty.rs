use std::{
    cmp::Ordering,
    collections::{BTreeSet, HashMap},
    fmt,
    hash::{Hash, Hasher},
    ops::{BitAnd, BitOr, Sub},
};

use itertools::{EitherOrBoth, Itertools};

use super::{FileId, NameId, VarDeclType};
use crate::game_data::{FormSet, FormType};

const MAX_UNION_PARTS: usize = 4;

#[derive(Debug, Clone)]
pub struct SymbolTable {
    pub map: HashMap<String, Symbol>,
}

impl SymbolTable {
    pub fn new() -> Self {
        Self { map: HashMap::new() }
    }
}

/// What a name is the name of.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Symbol {
    /// What a file declares: a variable, or the script itself, which every
    /// file knows by its name.
    Local(FileId, NameId),
    /// A command, by its name and not by the alias that a script has for it.
    Command(String),
    /// A form of the game or a plugin, by its editor ID.
    Form(String),
    /// What nothing declares, as the scripts that use it first spell it.
    Unknown(String),
}

/// How a value is being used, which decides the conversions open to it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Target {
    /// A parameter or operand.
    Value,
    /// Storage in a variable, which also takes numbers as form IDs.
    Variable,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Ty {
    Any,
    Set(TySet),
}

impl Ty {
    pub fn never() -> Self {
        Self::Set(TySet::default())
    }

    fn prim(prims: u8) -> Self {
        Self::Set(TySet { prims, ..Default::default() })
    }

    /// What a function returns that returns no value.
    pub fn void() -> Self {
        Self::prim(Prim::Void as u8)
    }

    /// What a variable holds that holds no form, no array and no string: it
    /// is declared without a value, or the ID of no form is stored in it. A
    /// command returns it that has no form or no array to return.
    ///
    /// It is 0 where the script runs, as what a function returns that
    /// returns no value is. That one is `void`, and says something else: a
    /// value of the function is not there to be none.
    pub fn none() -> Self {
        Self::prim(Prim::None as u8)
    }

    pub fn bool_() -> Self {
        Self::prim(Prim::Bool as u8)
    }

    pub fn number() -> Self {
        Self::prim(Prim::Number as u8)
    }

    pub fn string() -> Self {
        Self::prim(Prim::String as u8)
    }

    pub fn ref_() -> Self {
        Self::forms(FormSet::ALL)
    }

    pub fn forms(forms: FormSet) -> Self {
        Self::Set(TySet { forms, ..Default::default() })
    }

    pub fn form(form: FormType) -> Self {
        Self::forms(FormSet::from_arr(&[form]))
    }

    fn lit(lit: Lit) -> Self {
        Self::Set(TySet { lits: BTreeSet::from([lit]), ..Default::default() })
    }

    pub fn bool_lit(value: bool) -> Self {
        Self::lit(Lit::Bool(value))
    }

    pub fn number_lit(value: f64) -> Self {
        Self::lit(Lit::Number(value.to_bits()))
    }

    pub fn string_lit(value: &str) -> Self {
        Self::lit(Lit::Str(value.into()))
    }

    pub fn arrays(kinds: ArrayKinds, elem: Ty) -> Self {
        Self::Set(TySet { array: Some(Box::new(ArrayTy { kinds, elem })), ..Default::default() })
    }

    /// A packed array.
    #[cfg(test)]
    pub fn array(elem: Ty) -> Self {
        Self::arrays(ArrayKinds::ARRAY, elem)
    }

    /// A map with number keys.
    #[cfg(test)]
    pub fn map(elem: Ty) -> Self {
        Self::arrays(ArrayKinds::MAP, elem)
    }

    #[cfg(test)]
    pub fn string_map(elem: Ty) -> Self {
        Self::arrays(ArrayKinds::STRING_MAP, elem)
    }

    /// What an `array` variable holds.
    pub fn any_array() -> Self {
        Self::arrays(ArrayKinds::ALL, Self::Any)
    }

    pub fn pair(key: Ty, value: Ty) -> Self {
        Self::Set(TySet { pair: Some(Box::new(PairTy { key, value })), ..Default::default() })
    }

    pub fn func(sig: FunctionSignature) -> Self {
        Self::Set(TySet {
            forms: FormSet::from_arr(&[FormType::SCPT]),
            func: Some(Box::new(sig)),
            ..Default::default()
        })
    }

    pub fn is_any(&self) -> bool {
        matches!(self, Self::Any)
    }

    pub fn is_never(&self) -> bool {
        matches!(self, Self::Set(x) if x.is_empty())
    }

    /// Whether the type has no value of a kind: it is `never`, or the `none`
    /// that a variable of any kind holds which holds nothing.
    pub fn is_nothing(&self) -> bool {
        matches!(self, Self::Set(x) if x.without_none().is_empty())
    }

    /// Whether the type is `none`, and no more: what has it holds nothing
    /// for sure.
    pub fn is_none(&self) -> bool {
        self.is_nothing() && !self.is_never()
    }

    /// What the type is of when it isn't nothing, which is all that a
    /// message about its kind has a use for.
    pub fn kind(&self) -> Self {
        if self.is_nothing() { self.clone() } else { self.diff(&Self::none()) }
    }

    /// The type, and the nothing that a variable of its kind holds before a
    /// form, an array or a string is stored in it. A number is never nothing:
    /// it is 0.
    pub fn or_nothing(&self) -> Self {
        match self {
            Self::Set(x) if x.holds_nothing() => self.union(&Self::none()),
            _ => self.clone(),
        }
    }

    /// What a `ref` variable holds that a value of the type is stored in. A
    /// number is the ID of a form there, and no number: 0 is the ID of no
    /// form, and any other one might be the one of any form, or of none.
    pub fn stored_in_ref(&self) -> Self {
        let ids = match self {
            Self::Any => return Self::Any,
            Self::Set(_) => self.intersect(&Self::number().union(&Self::bool_())),
        };
        if ids.is_never() {
            return self.clone();
        }

        let zero = Self::number_lit(0.0).union(&Self::bool_lit(false));
        let forms = if ids.is_subset(&zero) { Self::none() } else { Self::ref_().or_nothing() };
        self.diff(&ids).union(&forms)
    }

    pub fn as_array(&self) -> Option<&ArrayTy> {
        match self {
            Self::Set(x) => x.array.as_deref(),
            Self::Any => None,
        }
    }

    pub fn as_pair(&self) -> Option<&PairTy> {
        match self {
            Self::Set(x) => x.pair.as_deref(),
            Self::Any => None,
        }
    }

    pub fn as_func(&self) -> Option<&FunctionSignature> {
        match self {
            Self::Set(x) => x.func.as_deref(),
            Self::Any => None,
        }
    }

    /// The signature of a type that is a function and nothing else.
    fn as_only_func(&self) -> Option<&FunctionSignature> {
        match self {
            Self::Set(x) if x.is_only_func() => x.func.as_deref(),
            _ => None,
        }
    }

    pub fn form_set(&self) -> FormSet {
        match self {
            Self::Set(x) => x.forms,
            Self::Any => FormSet::ALL,
        }
    }

    pub fn is_form(&self) -> bool {
        // A form that might be none is one still.
        matches!(
            self,
            Self::Set(x) if !x.forms.is_empty()
                && x.prims & !(Prim::None as u8) == 0
                && x.lits.is_empty()
                && x.array.is_none()
                && x.pair.is_none()
        )
    }

    pub fn union(&self, other: &Self) -> Self {
        match (self, other) {
            (Self::Any, _) | (_, Self::Any) => Self::Any,
            (Self::Set(a), Self::Set(b)) => Self::Set(a.union(b)),
        }
    }

    pub fn intersect(&self, other: &Self) -> Self {
        match (self, other) {
            (Self::Any, x) | (x, Self::Any) => x.clone(),
            (Self::Set(a), Self::Set(b)) => Self::Set(a.intersect(b)),
        }
    }

    pub fn diff(&self, other: &Self) -> Self {
        match (self, other) {
            (_, Self::Any) => Self::never(),
            (Self::Any, _) => Self::Any,
            (Self::Set(a), Self::Set(b)) => Self::Set(a.diff(b)),
        }
    }

    pub fn overlaps(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Any, x) | (x, Self::Any) => !x.is_never(),
            (Self::Set(a), Self::Set(b)) => a.overlaps(b),
        }
    }

    pub fn is_subset(&self, other: &Self) -> bool {
        self.diff(other).is_never()
    }

    /// Whether a value of the type can be what the target takes. A value that
    /// might be nothing is told by what else it might be: that it is nothing
    /// where it is used is not known. One that is nothing for sure only goes
    /// where nothing does.
    pub fn reaches(&self, target: &Self, kind: Target) -> bool {
        if self.is_any() || self.is_never() || target.is_any() || target.is_never() {
            return true;
        }
        // Any value is valid as a condition, and bool params are conditions.
        if *target == Self::bool_() {
            return true;
        }
        let none = Self::none();
        if self.is_nothing() {
            return target.overlaps(&none);
        }
        let (value, target) = (self.diff(&none), target.diff(&none));
        if target.is_never() || value.overlaps(&target) {
            return true;
        }
        let numeric = Self::number().union(&Self::bool_());
        value.overlaps(&numeric)
            && (target.overlaps(&numeric)
                || (kind == Target::Variable && target.overlaps(&Self::ref_())))
    }

    pub fn without_elements(&self) -> Self {
        let mut ty = self.clone();
        if let Self::Set(TySet { array: Some(array), .. }) = &mut ty {
            array.elem = Self::Any;
        }
        ty
    }

    /// The type with its literals as the primitives they belong to. A literal
    /// only describes one value, so anything that outlives or derives from that
    /// value needs this.
    pub fn widened(&self) -> Self {
        let Self::Set(x) = self else { return Self::Any };
        let mut set = x.clone();
        set.prims = set.lits.iter().fold(set.prims, |acc, x| acc | x.prim());
        set.lits.clear();
        if let Some(array) = &mut set.array {
            array.elem = array.elem.widened();
        }
        if let Some(pair) = &mut set.pair {
            pair.key = pair.key.widened();
            pair.value = pair.value.widened();
        }
        if let Some(func) = &mut set.func {
            func.ret = func.ret.widened();
            func.params = func.params.iter().map(Self::widened).collect();
        }
        Self::Set(set)
    }

    pub fn to_string_with_name(&self, name: &str) -> String {
        match self.as_only_func() {
            Some(sig) => format!("fn {name}{}", sig.params_ret_string()),
            None => format!("{self} {name}"),
        }
    }
}

impl From<VarDeclType> for Ty {
    fn from(value: VarDeclType) -> Self {
        match value {
            VarDeclType::Int | VarDeclType::Double | VarDeclType::Float => Ty::number(),
            // A variable of these holds nothing until something is stored
            // in it.
            VarDeclType::Ref => Ty::ref_().or_nothing(),
            VarDeclType::String => Ty::string().or_nothing(),
            VarDeclType::Array => Ty::any_array().or_nothing(),
            VarDeclType::Unknown => Ty::Any,
        }
    }
}

impl fmt::Display for Ty {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let set = match self {
            Self::Any => return f.write_str("any"),
            Self::Set(x) if x.is_empty() => return f.write_str("never"),
            Self::Set(x) => x,
        };

        // A long union shortens what has something to stand for it: literals
        // to their primitives, then forms to their ancestor.
        let mut parts = set.parts(false);

        if parts.len() > MAX_UNION_PARTS
            && let Self::Set(widened) = self.widened()
        {
            parts = widened.parts(false);

            if parts.len() > MAX_UNION_PARTS {
                parts = widened.parts(true);
            }
        }

        // What a function returns besides no value comes first.
        if set.prims & (Prim::Void as u8) != 0 {
            parts.push("void".to_string());
        }
        let string = parts.join(" | ");

        // What might be none is its kind with a `?`, where it has one kind
        // to put it after.
        let is_one_kind = parts.len() == 1 && set.prims & (Prim::Void as u8) == 0;
        match (set.prims & (Prim::None as u8) != 0, parts.len()) {
            (false, _) => f.write_str(&string),
            (true, 0) => f.write_str("none"),
            (true, _) if is_one_kind => write!(f, "{string}?"),
            (true, _) => write!(f, "{string} | none"),
        }
    }
}

/// A single value of a primitive.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum Lit {
    Bool(bool),
    /// The bits of the value, since `f64` isn't `Eq`.
    Number(u64),
    Str(Caseless),
}

impl Lit {
    /// The primitive the value belongs to.
    fn prim(&self) -> u8 {
        match self {
            Self::Bool(_) => Prim::Bool as u8,
            Self::Number(_) => Prim::Number as u8,
            Self::Str(_) => Prim::String as u8,
        }
    }
}

impl fmt::Display for Lit {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Bool(x) => write!(f, "{x}"),
            Self::Number(x) => {
                let value = f64::from_bits(*x);
                // Every digit of a number that takes hundreds of them says
                // less than its exponent does.
                let is_long = value != 0.0 && !(1e-7..1e21).contains(&value.abs());
                if is_long { write!(f, "{value:e}") } else { write!(f, "{value}") }
            }
            Self::Str(x) => write!(f, "\"{x}\""),
        }
    }
}

/// A string that compares without case, as NVSE compares strings, and keeps
/// the spelling it was written with to show.
#[derive(Debug, Clone)]
pub struct Caseless(Box<str>);

impl Caseless {
    fn folded(&self) -> impl Iterator<Item = u8> + '_ {
        self.0.bytes().map(|x| x.to_ascii_lowercase())
    }
}

impl From<&str> for Caseless {
    fn from(value: &str) -> Self {
        Self(value.into())
    }
}

impl PartialEq for Caseless {
    fn eq(&self, other: &Self) -> bool {
        self.0.eq_ignore_ascii_case(&other.0)
    }
}

impl Eq for Caseless {}

impl PartialOrd for Caseless {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for Caseless {
    fn cmp(&self, other: &Self) -> Ordering {
        self.folded().cmp(other.folded())
    }
}

impl Hash for Caseless {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.folded().for_each(|x| state.write_u8(x));
        // Ends the string, as `str` does, so that it isn't a prefix of what's
        // hashed after it.
        state.write_u8(0xFF);
    }
}

impl fmt::Display for Caseless {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.0)
    }
}

/// NVSE's `key::value`.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct PairTy {
    pub key: Ty,
    pub value: Ty,
}

impl PairTy {
    fn overlaps(&self, other: &Self) -> bool {
        self.key.overlaps(&other.key) && self.value.overlaps(&other.value)
    }
}

#[derive(strum::VariantArray)]
#[repr(u8)]
pub enum Prim {
    Void = 1 << 0,
    Bool = 1 << 1,
    Number = 1 << 2,
    String = 1 << 3,
    None = 1 << 4,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TySet {
    prims: u8,
    /// Single values of the primitives that `prims` doesn't already cover.
    lits: BTreeSet<Lit>,
    forms: FormSet,
    array: Option<Box<ArrayTy>>,
    pair: Option<Box<PairTy>>,
    /// Signature of the callable forms in this set. It refines the `SCPT` part
    /// of `forms`, so `None` with `SCPT` present means "any script".
    func: Option<Box<FunctionSignature>>,
}

impl TySet {
    fn is_empty(&self) -> bool {
        self.prims == 0
            && self.lits.is_empty()
            && self.forms.is_empty()
            && self.array.is_none()
            && self.pair.is_none()
    }

    fn without_none(&self) -> Self {
        Self { prims: self.prims & !(Prim::None as u8), ..self.clone() }
    }

    /// Whether a variable of the type can hold nothing: one for forms, arrays
    /// or strings.
    fn holds_nothing(&self) -> bool {
        let string = Prim::String as u8;
        !self.forms.is_empty()
            || self.array.is_some()
            || self.prims & string != 0
            || self.lits.iter().any(|x| x.prim() == string)
    }

    fn has_lit(&self, lit: &Lit) -> bool {
        self.prims & lit.prim() != 0 || self.lits.contains(lit)
    }

    /// Keeps one representation per set, so that equal sets compare equal.
    fn normalized(mut self) -> Self {
        if [true, false].iter().all(|x| self.lits.contains(&Lit::Bool(*x))) {
            self.prims |= Prim::Bool as u8;
        }
        let prims = self.prims;
        self.lits.retain(|x| prims & x.prim() == 0);
        self
    }

    fn has_any_script(&self) -> bool {
        self.func.is_none() && self.forms.contains(FormType::SCPT)
    }

    /// Whether the set is a function and nothing else.
    fn is_only_func(&self) -> bool {
        let forms = FormSet::from_arr(&[FormType::SCPT]);
        self.func.is_some()
            && *self == Self { forms, func: self.func.clone(), ..Default::default() }
    }

    fn union(&self, other: &Self) -> Self {
        let array = match (&self.array, &other.array) {
            (Some(a), Some(b)) => {
                Some(Box::new(ArrayTy { kinds: a.kinds | b.kinds, elem: a.elem.union(&b.elem) }))
            }
            (x, None) | (None, x) => x.clone(),
        };
        let pair = match (&self.pair, &other.pair) {
            (Some(a), Some(b)) => {
                Some(Box::new(PairTy { key: a.key.union(&b.key), value: a.value.union(&b.value) }))
            }
            (x, None) | (None, x) => x.clone(),
        };

        let func = match (&self.func, &other.func) {
            _ if self.has_any_script() || other.has_any_script() => None,
            (Some(a), Some(b)) => Some(Box::new(a.union(b))),
            (x, None) | (None, x) => x.clone(),
        };

        Self {
            prims: self.prims | other.prims,
            lits: self.lits.union(&other.lits).cloned().collect(),
            forms: self.forms | other.forms,
            array,
            pair,
            func,
        }
        .normalized()
    }

    fn intersect(&self, other: &Self) -> Self {
        let forms = self.forms & other.forms;
        let array = match (&self.array, &other.array) {
            (Some(a), Some(b)) if !(a.kinds & b.kinds).is_empty() => Some(Box::new(ArrayTy {
                kinds: a.kinds & b.kinds,
                elem: a.elem.intersect(&b.elem),
            })),
            _ => None,
        };
        let pair = match (&self.pair, &other.pair) {
            (Some(a), Some(b)) if a.overlaps(b) => Some(Box::new(PairTy {
                key: a.key.intersect(&b.key),
                value: a.value.intersect(&b.value),
            })),
            _ => None,
        };

        let func = match (&self.func, &other.func) {
            _ if !forms.contains(FormType::SCPT) => None,
            (Some(a), Some(b)) => Some(Box::new(a.intersect(b))),
            (x, None) | (None, x) => x.clone(),
        };
        let lits = self.lits.iter().filter(|x| other.has_lit(x));
        let lits = lits.chain(other.lits.iter().filter(|x| self.has_lit(x))).cloned().collect();

        Self { prims: self.prims & other.prims, lits, forms, array, pair, func }.normalized()
    }

    fn diff(&self, other: &Self) -> Self {
        let mut removed = other.forms;

        if let Some(other_func) = &other.func
            && self.func.as_ref().is_none_or(|x| x != other_func)
        {
            removed -= FormSet::from_arr(&[FormType::SCPT]);
        }

        let forms = self.forms - removed;
        let array = match (&self.array, &other.array) {
            (Some(a), Some(b)) if a.elem.is_subset(&b.elem) => Some(a.kinds - b.kinds)
                .filter(|x| !x.is_empty())
                .map(|kinds| Box::new(ArrayTy { kinds, elem: a.elem.clone() })),
            (x, _) => x.clone(),
        };
        let pair = match (&self.pair, &other.pair) {
            (Some(a), Some(b)) if a.key.is_subset(&b.key) && a.value.is_subset(&b.value) => None,
            (x, _) => x.clone(),
        };

        Self {
            prims: self.prims & !other.prims,
            lits: self.lits.iter().filter(|x| !other.has_lit(x)).cloned().collect(),
            forms,
            array,
            pair,
            func: self.func.clone().filter(|_| forms.contains(FormType::SCPT)),
        }
    }

    fn overlaps(&self, other: &Self) -> bool {
        self.prims & other.prims != 0
            || self.lits.iter().any(|x| other.has_lit(x))
            || other.lits.iter().any(|x| self.has_lit(x))
            || !(self.forms & other.forms).is_empty()
            || self.array.iter().zip(&other.array).any(|(a, b)| !(a.kinds & b.kinds).is_empty())
            || self.pair.iter().zip(&other.pair).any(|(a, b)| a.overlaps(b))
    }

    /// The forms that show as themselves, rather than as part of a signature.
    fn shown_forms(&self) -> FormSet {
        if self.func.is_some() {
            self.forms - FormSet::from_arr(&[FormType::SCPT])
        } else {
            self.forms
        }
    }

    /// The members of the union, with its forms as their ancestor if
    /// `collapse_forms` is set.
    fn parts(&self, collapse_forms: bool) -> Vec<String> {
        let mut parts = vec![];

        for (flag, name) in [
            (Prim::Bool as u8, "bool"),
            (Prim::Number as u8, "number"),
            (Prim::String as u8, "string"),
        ] {
            if self.prims & flag != 0 {
                parts.push(name.to_string());
            }
        }
        parts.extend(self.lits.iter().map(Lit::to_string));

        // In a union the signature is in parentheses, so that its return type
        // ends where it does.
        match &self.func {
            Some(sig) if self.is_only_func() => parts.push(sig.to_string()),
            Some(sig) => parts.push(format!("({sig})")),
            None => (),
        }

        let forms = self.shown_forms();
        if collapse_forms && !forms.is_empty() {
            parts.push(forms.ancestor().to_string());
        } else {
            parts.extend(forms.names());
        }

        if let Some(array) = &self.array {
            parts.push(array.to_string());
        }

        if let Some(pair) = &self.pair {
            parts.push(format!("pair<{}, {}>", pair.key, pair.value));
        }

        parts
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ArrayTy {
    pub kinds: ArrayKinds,
    pub elem: Ty,
}

impl fmt::Display for ArrayTy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.kinds == ArrayKinds::ALL && self.elem.is_any() {
            f.write_str("array")
        } else if (self.kinds & ArrayKinds::ARRAY).is_empty() {
            write!(f, "map<{}, {}>", self.kinds.key(), self.elem)
        } else {
            write!(f, "array<{}>", self.elem)
        }
    }
}

/// NVSE's `ContainerType`. An array never changes kind, so these are disjoint.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ArrayKinds(u8);

impl ArrayKinds {
    pub const ALL: Self = Self(Self::ARRAY.0 | Self::MAP.0 | Self::STRING_MAP.0);
    /// Packed: number keys that count up from 0.
    pub const ARRAY: Self = Self(1 << 0);
    pub const MAP: Self = Self(1 << 1);
    pub const STRING_MAP: Self = Self(1 << 2);

    /// The kinds a key of this type can subscript.
    pub fn for_key(key: &Ty) -> Self {
        let number = key.overlaps(&Ty::number()) || key.overlaps(&Ty::bool_());
        match (number, key.overlaps(&Ty::string())) {
            (true, false) => Self::ARRAY | Self::MAP,
            (false, true) => Self::STRING_MAP,
            _ => Self::ALL,
        }
    }

    pub fn is_empty(self) -> bool {
        self.0 == 0
    }

    /// The type of the keys of these kinds.
    pub fn key(self) -> Ty {
        let number = !(self & (Self::ARRAY | Self::MAP)).is_empty();
        let string = !(self & Self::STRING_MAP).is_empty();
        match (number, string) {
            (true, false) => Ty::number(),
            (false, true) => Ty::string(),
            _ => Ty::number().union(&Ty::string()),
        }
    }
}

impl BitOr for ArrayKinds {
    type Output = Self;

    fn bitor(self, rhs: Self) -> Self {
        Self(self.0 | rhs.0)
    }
}

impl BitAnd for ArrayKinds {
    type Output = Self;

    fn bitand(self, rhs: Self) -> Self {
        Self(self.0 & rhs.0)
    }
}

impl Sub for ArrayKinds {
    type Output = Self;

    fn sub(self, rhs: Self) -> Self {
        Self(self.0 & !rhs.0)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FunctionSignature {
    pub ret: Ty,
    pub params: Vec<Ty>,
}

impl FunctionSignature {
    fn merge(&self, other: &Self, ret: Ty, f: impl Fn(&Ty, &Ty) -> Ty) -> Self {
        let params = self
            .params
            .iter()
            .zip_longest(other.params.iter())
            .map(|x| match x {
                EitherOrBoth::Both(a, b) => f(a, b),
                EitherOrBoth::Left(x) | EitherOrBoth::Right(x) => x.clone(),
            })
            .collect();

        Self { ret, params }
    }

    fn union(&self, other: &Self) -> Self {
        self.merge(other, self.ret.union(&other.ret), Ty::union)
    }

    fn intersect(&self, other: &Self) -> Self {
        self.merge(other, self.ret.intersect(&other.ret), Ty::intersect)
    }

    fn params_ret_string(&self) -> String {
        let params = self.params.iter().map(Ty::to_string).join(", ");
        if self.ret == Ty::void() {
            format!("({params})")
        } else {
            format!("({params}) -> {}", self.ret)
        }
    }
}

impl fmt::Display for FunctionSignature {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "fn{}", self.params_ret_string())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::game_data::form_sets;

    fn actor() -> Ty {
        Ty::forms(form_sets::ACTOR)
    }

    #[test]
    fn ref_is_the_set_of_all_forms() {
        assert!(actor().is_subset(&Ty::ref_()));
        assert!(Ty::form(FormType::WEAP).is_subset(&Ty::ref_()));
        assert!(!Ty::ref_().is_subset(&actor()));
    }

    #[test]
    fn lambdas_are_forms() {
        let lambda = Ty::func(FunctionSignature { ret: Ty::number(), params: vec![] });
        assert!(lambda.is_subset(&Ty::ref_()));
        assert!(lambda.overlaps(&Ty::ref_()));
        assert_eq!(lambda.union(&Ty::ref_()), Ty::ref_());
        assert_eq!(lambda.intersect(&Ty::ref_()), lambda);
    }

    #[test]
    fn actor_covers_characters_and_creatures() {
        assert!(Ty::form(FormType::ACHR).is_subset(&actor()));
        assert!(Ty::form(FormType::ACRE).is_subset(&actor()));
        assert!(!actor().overlaps(&Ty::forms(form_sets::ACTOR_BASE)));
    }

    #[test]
    fn types_intersect_subtract_and_overlap_as_sets() {
        let ty = Ty::number().union(&Ty::string());
        assert_eq!(ty.intersect(&Ty::string()), Ty::string());
        assert_eq!(ty.diff(&Ty::string()), Ty::number());
        assert!(ty.overlaps(&Ty::number()));
        assert!(!ty.overlaps(&Ty::ref_()));
        assert!(Ty::number().intersect(&Ty::string()).is_never());
    }

    #[test]
    fn subtracting_forms_in_place_only_removes_them() {
        let mut forms = FormSet::from_arr(&[FormType::WEAP]);
        forms -= FormSet::from_arr(&[FormType::ARMO]);
        assert_eq!(forms, FormSet::from_arr(&[FormType::WEAP]));

        let mut forms = form_sets::ACTOR;
        forms -= FormSet::from_arr(&[FormType::ACHR, FormType::WEAP]);
        assert_eq!(forms, FormSet::from_arr(&[FormType::ACRE]));
    }

    #[test]
    fn any_is_not_never() {
        assert!(Ty::Any.overlaps(&Ty::number()));
        assert!(!Ty::Any.overlaps(&Ty::never()));
        assert_eq!(Ty::Any.union(&Ty::number()), Ty::Any);
        assert_eq!(Ty::Any.intersect(&Ty::number()), Ty::number());
        assert_eq!(Ty::Any.diff(&Ty::number()), Ty::Any);
        assert!(Ty::number().diff(&Ty::Any).is_never());
    }

    #[test]
    fn large_unions_only_collapse_their_forms() {
        let not_actor = Ty::ref_().diff(&actor());
        assert_eq!(Ty::number().union(&not_actor).to_string(), "number | ref");
        let ty = [FormType::WEAP, FormType::ARMO, FormType::AMMO, FormType::MISC]
            .iter()
            .fold(Ty::number().union(&Ty::string()), |acc, x| acc.union(&Ty::form(*x)));
        assert_eq!(ty.to_string(), "number | string | InventoryItem");
    }

    #[test]
    fn numbers_and_bools_are_disjoint_from_refs() {
        assert!(!Ty::number().overlaps(&Ty::ref_()));
        assert!(!Ty::bool_().overlaps(&Ty::number()));
    }

    #[test]
    fn arrays_of_a_kind_share_the_empty_array() {
        assert!(Ty::array(Ty::string()).overlaps(&Ty::array(Ty::number())));
        assert!(!Ty::array(Ty::string()).overlaps(&Ty::string()));
    }

    #[test]
    fn array_kinds_are_disjoint() {
        let (array, map) = (Ty::array(Ty::Any), Ty::map(Ty::Any));
        let string_map = Ty::string_map(Ty::Any);
        assert!(!array.overlaps(&map));
        assert!(!map.overlaps(&string_map));
        assert!(array.intersect(&string_map).is_never());
        for ty in [&array, &map, &string_map] {
            assert!(ty.is_subset(&Ty::any_array()));
            assert!(ty.overlaps(&Ty::any_array()));
            assert_eq!(ty.intersect(&Ty::any_array()), *ty);
        }
        assert_eq!(array.union(&map).union(&string_map), Ty::any_array());
        assert_eq!(Ty::any_array().diff(&array), map.union(&string_map));
    }

    #[test]
    fn array_keys_follow_their_kind() {
        assert_eq!(ArrayKinds::ARRAY.key(), Ty::number());
        assert_eq!(ArrayKinds::MAP.key(), Ty::number());
        assert_eq!(ArrayKinds::STRING_MAP.key(), Ty::string());
        assert_eq!(ArrayKinds::ALL.key(), Ty::number().union(&Ty::string()));
        assert_eq!(ArrayKinds::for_key(&Ty::number_lit(0.0)), ArrayKinds::ARRAY | ArrayKinds::MAP);
        assert_eq!(ArrayKinds::for_key(&Ty::bool_()), ArrayKinds::ARRAY | ArrayKinds::MAP);
        assert_eq!(ArrayKinds::for_key(&Ty::string_lit("a")), ArrayKinds::STRING_MAP);
        assert_eq!(ArrayKinds::for_key(&Ty::Any), ArrayKinds::ALL);
    }

    #[test]
    fn map_kinds_display_their_key() {
        let maps = Ty::map(Ty::number()).union(&Ty::string_map(Ty::number()));
        assert_eq!(maps.to_string(), "map<number | string, number>");
        assert_eq!(Ty::array(Ty::Any).to_string(), "array<any>");
    }

    #[test]
    fn literals_are_values_of_their_primitive() {
        let a = Ty::string_lit("a");
        assert!(a.is_subset(&Ty::string()));
        assert!(!Ty::string().is_subset(&a));
        assert!(a.overlaps(&Ty::string()));
        assert!(!a.overlaps(&Ty::number()));
        assert!(!a.overlaps(&Ty::string_lit("b")));
        assert!(Ty::number_lit(1.0).is_subset(&Ty::number()));
        assert!(Ty::bool_lit(true).is_subset(&Ty::bool_()));
    }

    #[test]
    fn literals_intersect_and_subtract_as_sets_of_values() {
        let (a, b) = (Ty::string_lit("a"), Ty::string_lit("b"));
        let both = a.union(&b);
        assert_eq!(both.intersect(&a), a);
        assert_eq!(both.diff(&a), b);
        assert_eq!(a.intersect(&Ty::string()), a);
        assert_eq!(Ty::string().intersect(&a), a);
        assert!(a.intersect(&b).is_never());
        assert!(a.diff(&Ty::string()).is_never());
        assert_eq!(a.union(&Ty::string()), Ty::string());
        // There's no way to write "every string but this one".
        assert_eq!(Ty::string().diff(&a), Ty::string());
    }

    #[test]
    fn both_bools_are_bool() {
        assert_eq!(Ty::bool_lit(true).union(&Ty::bool_lit(false)), Ty::bool_());
    }

    #[test]
    fn strings_compare_without_case() {
        assert_eq!(Ty::string_lit("StringMap"), Ty::string_lit("stringmap"));
        assert!(Ty::string_lit("StringMap").overlaps(&Ty::string_lit("STRINGMAP")));
        let both = Ty::string_lit("Map").union(&Ty::string_lit("map"));
        assert_eq!(both, Ty::string_lit("MAP"));
    }

    #[test]
    fn strings_keep_their_spelling() {
        assert_eq!(Ty::string_lit("StringMap").to_string(), "\"StringMap\"");
        let both = Ty::string_lit("Map").union(&Ty::string_lit("map"));
        assert_eq!(both.to_string(), "\"Map\"");
    }

    #[test]
    fn widening_replaces_literals_with_their_primitives() {
        let ty = Ty::string_lit("a").union(&Ty::number_lit(1.0)).union(&Ty::form(FormType::WEAP));
        let expected = Ty::string().union(&Ty::number()).union(&Ty::form(FormType::WEAP));
        assert_eq!(ty.widened(), expected);
        assert_eq!(Ty::array(Ty::string_lit("a")).widened(), Ty::array(Ty::string()));
        assert_eq!(Ty::Any.widened(), Ty::Any);
    }

    #[test]
    fn pairs_overlap_through_their_key_and_value() {
        let pair = Ty::pair(Ty::number(), Ty::Any);
        assert!(pair.overlaps(&Ty::pair(Ty::number(), Ty::string())));
        assert!(!pair.overlaps(&Ty::pair(Ty::string(), Ty::string())));
        assert!(!pair.overlaps(&Ty::number()));
        assert_eq!(pair.to_string(), "pair<number, any>");
    }

    #[test]
    fn reaches_follows_the_conversion_rules() {
        use Target::*;

        let ref_ = Ty::ref_();
        let number = Ty::number();
        assert!(number.reaches(&ref_, Variable));
        assert!(Ty::bool_().reaches(&ref_, Variable));
        assert!(!number.reaches(&ref_, Value));
        assert!(!ref_.reaches(&number, Value));
        assert!(!ref_.reaches(&number, Variable));
        assert!(Ty::bool_().reaches(&number, Value));
        assert!(number.reaches(&Ty::bool_(), Value));
        assert!(ref_.reaches(&Ty::bool_(), Value));
        assert!(number.union(&ref_).reaches(&ref_, Value));
        assert!(!Ty::string().reaches(&number, Value));
        assert!(Ty::Any.reaches(&number, Value));
        assert!(Ty::never().reaches(&number, Value));
    }

    #[test]
    fn a_type_displays_as_its_name() {
        assert_eq!(Ty::ref_().to_string(), "ref");
        assert_eq!(actor().to_string(), "Actor");
        assert_eq!(Ty::array(Ty::string()).to_string(), "array<string>");
        assert_eq!(Ty::string_map(Ty::number()).to_string(), "map<string, number>");
        assert_eq!(Ty::map(Ty::string()).to_string(), "map<number, string>");
        assert_eq!(Ty::any_array().to_string(), "array");
        assert_eq!(Ty::number().union(&Ty::none()).to_string(), "number?");
        assert_eq!(Ty::none().to_string(), "none");
        assert_eq!(Ty::ref_().union(&Ty::string()).or_nothing().to_string(), "string | ref | none");
        // What a function returns where it returns no value is no kind.
        assert_eq!(Ty::void().to_string(), "void");
        assert_eq!(Ty::number().union(&Ty::void()).to_string(), "number | void");
        assert_eq!(Ty::void().union(&Ty::none()).to_string(), "void | none");
        assert_eq!(Ty::ref_().diff(&actor()).to_string(), "ref");
    }

    #[test]
    fn functions_in_unions_keep_the_other_members() {
        let lambda = Ty::func(FunctionSignature { ret: Ty::number(), params: vec![] });
        assert_eq!(lambda.to_string_with_name("f"), "fn f() -> number");

        let ty = lambda.union(&Ty::string());
        assert_eq!(ty.to_string(), "string | (fn() -> number)");
        assert_eq!(ty.to_string_with_name("f"), "string | (fn() -> number) f");
        assert_eq!(lambda.union(&Ty::none()).to_string(), "(fn() -> number)?");
        assert_eq!(lambda.union(&Ty::form(FormType::WEAP)).to_string(), "(fn() -> number) | WEAP");
    }

    #[test]
    fn literals_display_as_values() {
        assert_eq!(Ty::string_lit("a").to_string(), "\"a\"");
        assert_eq!(Ty::number_lit(1.5).to_string(), "1.5");
        // A number is a `double`, and has every digit of one.
        assert_eq!(Ty::number_lit(16777217.0).to_string(), "16777217");
        assert_eq!(Ty::number_lit(4294967295.0).to_string(), "4294967295");
        assert_eq!(Ty::number_lit(0.1).to_string(), "0.1");
        assert_ne!(Ty::number_lit(16777217.0), Ty::number_lit(16777216.0));
        // One that is too long to read has an exponent.
        assert_eq!(Ty::number_lit(1e20).to_string(), "100000000000000000000");
        assert_eq!(Ty::number_lit(1e21).to_string(), "1e21");
        assert_eq!(Ty::number_lit(1.5e300).to_string(), "1.5e300");
        assert_eq!(Ty::number_lit(0.0000001).to_string(), "0.0000001");
        assert_eq!(Ty::number_lit(0.00000001).to_string(), "1e-8");
        assert_eq!(Ty::number_lit(0.0).to_string(), "0");
        assert_eq!(Ty::bool_lit(true).to_string(), "true");
        assert_eq!(Ty::string_lit("a").union(&Ty::none()).to_string(), "\"a\"?");
    }

    #[test]
    fn large_literal_unions_collapse_to_their_primitive() {
        let ty = ["a", "b", "c", "d", "e"]
            .iter()
            .fold(Ty::never(), |acc, x| acc.union(&Ty::string_lit(x)));
        assert_eq!(ty.to_string(), "string");
    }

    #[test]
    fn a_union_is_shortened_when_it_is_longer_than_the_most_parts() {
        let lits =
            |n: usize| (1..=n).fold(Ty::never(), |acc, x| acc.union(&Ty::number_lit(x as f64)));
        assert_eq!(MAX_UNION_PARTS, 4);
        assert_eq!(lits(4).to_string(), "1 | 2 | 3 | 4");
        assert_eq!(lits(5).to_string(), "number");

        // Forms stay as they are while the primitives are enough.
        let forms =
            |forms: &[FormType], ty: Ty| forms.iter().fold(ty, |acc, x| acc.union(&Ty::form(*x)));
        let three = [FormType::WEAP, FormType::ARMO, FormType::AMMO];
        assert_eq!(forms(&three, lits(2)).to_string(), "number | AMMO | ARMO | WEAP");
        let four = [FormType::WEAP, FormType::ARMO, FormType::AMMO, FormType::MISC];
        assert_eq!(forms(&four, lits(2)).to_string(), "number | InventoryItem");
    }

    #[test]
    fn nothing_displays_as_never() {
        assert_eq!(Ty::never().to_string(), "never");
        assert_eq!(Ty::number().intersect(&Ty::string()).to_string(), "never");
    }

    #[test]
    fn literals_of_a_primitive_widen_to_it_once() {
        let two = Ty::string_lit("a").union(&Ty::string_lit("b"));
        assert_eq!(two.widened(), Ty::string());
        let three = two.union(&Ty::string_lit("c"));
        assert_eq!(three.widened(), Ty::string());
        let ty = Ty::number_lit(1.0).union(&Ty::number_lit(2.0)).union(&Ty::string());
        assert_eq!(ty.widened(), Ty::number().union(&Ty::string()));
    }

    #[test]
    fn nothing_is_proven_against_a_target_that_is_nothing() {
        for kind in [Target::Value, Target::Variable] {
            assert!(Ty::number().reaches(&Ty::never(), kind));
            assert!(Ty::ref_().reaches(&Ty::never(), kind));
            assert!(Ty::string().reaches(&Ty::Any, kind));
        }
    }

    #[test]
    fn pairs_intersect_where_they_overlap() {
        let pair = Ty::pair(Ty::number(), Ty::Any);
        let both = pair.intersect(&Ty::pair(Ty::number(), Ty::string()));
        assert_eq!(both, Ty::pair(Ty::number(), Ty::string()));
        assert_eq!(pair.intersect(&Ty::pair(Ty::string(), Ty::string())), Ty::never());
    }

    #[test]
    fn a_function_is_one_of_the_scripts() {
        let lambda = Ty::func(FunctionSignature { ret: Ty::number(), params: vec![] });
        let other = Ty::func(FunctionSignature { ret: Ty::string(), params: vec![] });
        // Without a script there is no function, and so nothing at all.
        assert_eq!(lambda.intersect(&Ty::form(FormType::WEAP)), Ty::never());
        assert_eq!(lambda.intersect(&Ty::number()), Ty::never());

        // A function is all of itself, and none of another one.
        assert_eq!(lambda.diff(&lambda), Ty::never());
        assert_eq!(lambda.diff(&other), lambda);
        // One function is not every script.
        assert_eq!(Ty::ref_().diff(&lambda), Ty::ref_());
    }

    #[test]
    fn an_array_is_left_by_one_of_other_elements() {
        let strings = Ty::array(Ty::string());
        assert_eq!(strings.diff(&Ty::array(Ty::number())), strings);
        assert_eq!(strings.diff(&Ty::array(Ty::string())), Ty::never());
        assert_eq!(strings.diff(&Ty::any_array()), Ty::never());
        assert_eq!(
            Ty::any_array().diff(&Ty::array(Ty::Any)),
            Ty::arrays(ArrayKinds::MAP | ArrayKinds::STRING_MAP, Ty::Any)
        );
    }

    #[test]
    fn a_name_hashes_as_it_compares() {
        use std::hash::BuildHasher;

        let state = std::hash::RandomState::new();
        let hash = |names: &[&str]| {
            state.hash_one(names.iter().map(|x| Caseless::from(*x)).collect::<Vec<_>>())
        };
        assert_eq!(hash(&["Foo", "bar"]), hash(&["fOO", "BAR"]));
        // A name ends where it does, whatever is after it.
        assert_ne!(hash(&["ab", "c"]), hash(&["a", "bc"]));
        assert_ne!(hash(&["a"]), hash(&["b"]));
    }

    #[test]
    fn large_form_unions_collapse_to_their_ancestor() {
        let ty = [FormType::WEAP, FormType::ARMO, FormType::AMMO, FormType::MISC, FormType::KEYM]
            .iter()
            .fold(Ty::never(), |acc, x| acc.union(&Ty::form(*x)));
        assert_eq!(ty.to_string(), "InventoryItem");
    }
}
