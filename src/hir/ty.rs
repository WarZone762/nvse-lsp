use std::{
    cmp::Ordering,
    collections::{BTreeSet, HashMap},
    fmt,
    hash::{Hash, Hasher},
    ops::{BitAnd, BitOr, Sub},
    sync::Arc,
};

use itertools::Itertools;

use super::{FileId, NameId, VarDeclType};
use crate::game_data::{FormSet, FormType};

const MAX_UNION_PARTS: usize = 4;
/// The number of whole numbers in a row that show as the range of them.
const MIN_RANGE_LEN: usize = 3;
/// The width that the declaration of a function is one line within.
const MAX_DECLARATION_WIDTH: usize = 80;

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
        let array = ArrayTy { kinds, elem, key: None };
        Self::Set(TySet { array: Some(Box::new(array)), ..Default::default() })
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

    pub fn param(param: TyParam) -> Self {
        Self::Set(TySet { params: BTreeSet::from([param]), ..Default::default() })
    }

    /// An array of any kind, whose key type the parameter stands for.
    pub fn keyed(key: TyParam, elem: Ty) -> Self {
        let array = ArrayTy { kinds: ArrayKinds::ALL, elem, key: Some(key) };
        Self::Set(TySet { array: Some(Box::new(array)), ..Default::default() })
    }

    /// The type that goes by what a type parameter is, see [`MatchTy`].
    pub fn matching(on: TyParam, arms: Vec<(Ty, Ty)>) -> Self {
        Self::Set(TySet { matches: BTreeSet::from([MatchTy { on, arms }]), ..Default::default() })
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
        // A type parameter is not known to be a number, and stays what it
        // is.
        let ids = match self {
            Self::Any => return Self::Any,
            Self::Set(_) => self.without_params().intersect(&Self::number().union(&Self::bool_())),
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
                && x.params.is_empty()
                && x.matches.is_empty()
        )
    }

    /// The type parameters that the type is a union of, without the ones
    /// inside its arrays, pairs and functions.
    pub fn params(&self) -> impl Iterator<Item = &TyParam> {
        let params = match self {
            Self::Set(x) => Some(&x.params),
            Self::Any => None,
        };
        params.into_iter().flatten()
    }

    /// Whether the type is a type parameter or goes by one, or is a union
    /// with such a type: a value of it might be anything that the parameter
    /// leaves it to be.
    pub fn is_open(&self) -> bool {
        matches!(self, Self::Set(x) if !x.params.is_empty() || !x.matches.is_empty())
    }

    /// The type parameter that the type is, if it is one and nothing else.
    pub fn as_param(&self) -> Option<&TyParam> {
        match self {
            Self::Set(x) if x.params.len() == 1 && self.without_params().is_never() => {
                x.params.first().filter(|_| x.matches.is_empty())
            }
            _ => None,
        }
    }

    /// The type that goes by a type parameter that the type is, if it is one
    /// and nothing else.
    fn as_match(&self) -> Option<&MatchTy> {
        match self {
            Self::Set(x) if x.params.is_empty() && self.without_params().is_never() => {
                x.matches.first().filter(|_| x.matches.len() == 1)
            }
            _ => None,
        }
    }

    /// Whether a type parameter is anywhere in the type.
    pub fn has_params(&self) -> bool {
        let Self::Set(x) = self else { return false };
        !x.params.is_empty()
            || !x.matches.is_empty()
            || x.array.as_ref().is_some_and(|x| x.key.is_some() || x.elem.has_params())
            || x.pair.as_ref().is_some_and(|x| x.key.has_params() || x.value.has_params())
            || x.func.as_ref().is_some_and(|x| x.has_params())
    }

    /// The type without the type parameters that it is a union of, and
    /// without what goes by one.
    pub fn without_params(&self) -> Self {
        match self {
            Self::Set(x) if !x.params.is_empty() || !x.matches.is_empty() => {
                Self::Set(TySet { params: BTreeSet::new(), matches: BTreeSet::new(), ..x.clone() })
            }
            _ => self.clone(),
        }
    }

    /// The type with what it is for each type parameter that `arg_of` has
    /// something for, where it is a union with a type that goes by one. The
    /// parameters themselves stay.
    pub fn matched(&self, arg_of: &dyn Fn(&TyParam) -> Option<TyArg>) -> Self {
        let Self::Set(set) = self else { return Self::Any };
        if set.matches.is_empty() {
            return self.clone();
        }

        let mut rest = TySet { matches: BTreeSet::new(), ..set.clone() };
        let mut known = Self::never();
        for x in &set.matches {
            match arg_of(&x.on) {
                // An arm can go by a parameter itself.
                Some(arg) => known = known.union(&x.of(&arg.matched).matched(arg_of)),
                None => _ = rest.matches.insert(x.clone()),
            }
        }
        Self::Set(rest).union(&known)
    }

    /// The type with the types of the arms mapped, where it is a union with
    /// a type that goes by a type parameter.
    pub fn map_arms(&self, f: &dyn Fn(&Ty) -> Ty) -> Self {
        let set = match self {
            Self::Set(x) if !x.matches.is_empty() => x,
            _ => return self.clone(),
        };
        let map = |x: &MatchTy| MatchTy {
            on: x.on.clone(),
            arms: x.arms.iter().map(|(pat, ty)| (pat.clone(), f(ty))).collect(),
        };
        Self::Set(TySet { matches: set.matches.iter().map(map).collect(), ..set.clone() })
    }

    /// The type with each of its parameters as what `arg_of` has for it. A
    /// parameter that it has nothing for stays.
    pub fn subst(&self, arg_of: &dyn Fn(&TyParam) -> Option<TyArg>) -> Self {
        if !self.has_params() {
            return self.clone();
        }
        // What goes by a parameter is what it is for the parameter first.
        let Self::Set(set) = self.matched(arg_of) else { return Self::Any };

        let mut rest = TySet { params: BTreeSet::new(), matches: BTreeSet::new(), ..set.clone() };
        if let Some(array) = &mut rest.array {
            if let Some(arg) = array.key.as_ref().and_then(arg_of) {
                array.kinds = arg.kinds.unwrap_or(array.kinds);
                array.key = None;
            }
            array.elem = array.elem.subst(arg_of);
        }
        if let Some(pair) = &mut rest.pair {
            pair.key = pair.key.subst(arg_of);
            pair.value = pair.value.subst(arg_of);
        }
        if let Some(func) = &mut rest.func {
            **func = func.subst(arg_of);
        }

        let ty = set.params.iter().fold(Self::Set(rest), |acc, param| match arg_of(param) {
            Some(arg) => acc.union(&arg.ty),
            None => acc.union(&Self::param(param.clone())),
        });
        // What goes by a parameter that nothing is known of stays, with the
        // other parameters of its arms as what they are.
        let unknown = Self::Set(TySet { matches: set.matches, ..Default::default() });
        ty.union(&unknown.map_arms(&|x| x.subst(arg_of)))
    }

    /// The type with each of its parameters as its bound, which is all that
    /// is known of a parameter where no call says what it is.
    pub fn erased(&self) -> Self {
        self.subst(&|param| Some(TyArg::of_bound(param)))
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
            func.rest = func.rest.as_ref().map(Self::widened);
            for param in &mut func.params {
                param.ty = param.ty.widened();
            }
        }
        Self::Set(set)
    }

    pub fn to_string_with_name(&self, name: &str) -> String {
        match self.as_only_func() {
            Some(sig) => sig.declaration(name),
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

/// The alternate form, `{:#}`, shows a union in full however long it is: it
/// is for the types that a declaration says its values with, which a shorter
/// type would not stand for.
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
            && !f.alternate()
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

/// A type parameter of a generic function: a type that every call of the
/// function has its own for. Where no call says what it is, nothing is known
/// of it but its bound, so that no value is proven to be one of it, and none
/// not to be.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TyParam {
    /// The function that declares it. Two functions that both have a `T`
    /// have a parameter each.
    pub owner: ParamOwner,
    pub name: Arc<str>,
    /// What every type that it stands for is within.
    pub bound: Ty,
}

/// What declares a type parameter.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub enum ParamOwner {
    /// A command, by its name.
    Command(Arc<str>),
}

/// What a type parameter stands for at one call.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct TyArg {
    pub ty: Ty,
    /// The kinds of the arrays that have the parameter for their key type,
    /// if the call has such an array.
    pub kinds: Option<ArrayKinds>,
    /// What a `match` on the parameter goes by: the types of the values that
    /// are passed for it as they are, with the single values that `ty` has
    /// the primitives of.
    pub matched: Ty,
}

impl TyArg {
    /// What a type parameter stands for where no call says what it is, which
    /// is all that it can be.
    pub fn of_bound(param: &TyParam) -> Self {
        let bound = param.bound.erased();
        Self { ty: bound.clone(), kinds: None, matched: bound }
    }
}

/// A type that goes by what a type parameter is: `match K { "a" => number, _
/// => string }` is a number where `K` is `"a"`, and a string where it is
/// anything else.
///
/// The arms are in order, and each one is of what the ones before it left of
/// the parameter. Where no call says what the parameter is, the type is not
/// known: it might be the one of any arm.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct MatchTy {
    pub on: TyParam,
    /// The pattern of each arm, and the type that it has. A pattern of `any`
    /// is `_`, which takes what is left.
    pub arms: Vec<(Ty, Ty)>,
}

impl MatchTy {
    /// The type for what the parameter is: the union of the arms that it
    /// might be of. The arms after one that takes all that is left of it are
    /// none of them.
    ///
    /// A parameter that is of no arm says nothing, which leaves every arm:
    /// what is passed for it is then no value that it can be, or nothing.
    pub fn of(&self, param: &Ty) -> Ty {
        // That a value might be nothing says nothing of its arm, and neither
        // does one that the parameter can't be.
        let mut rest = param.intersect(&self.on.bound.erased()).diff(&Ty::none());
        let mut ty = Ty::never();
        for (pat, arm) in &self.arms {
            if !rest.overlaps(pat) {
                continue;
            }
            ty = ty.union(arm);
            if rest.is_subset(pat) {
                return ty;
            }
            rest = rest.diff(pat);
        }

        if ty.is_never() { self.any_arm() } else { ty }
    }

    fn any_arm(&self) -> Ty {
        self.arms.iter().fold(Ty::never(), |acc, x| acc.union(&x.1))
    }
}

impl MatchTy {
    fn arm_strings(&self) -> impl Iterator<Item = String> + '_ {
        // A pattern is the values that its arm is of, and shows every one.
        self.arms.iter().map(|(pat, ty)| match pat {
            Ty::Any => format!("_ => {ty}"),
            pat => format!("{pat:#} => {ty}"),
        })
    }

    /// The type with a line for each arm.
    fn lines(&self) -> String {
        let arms = self.arm_strings().map(|x| format!("    {x},\n")).collect::<String>();
        format!("match {} {{\n{arms}}}", self.on.name)
    }
}

impl fmt::Display for MatchTy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "match {} {{ {} }}", self.on.name, self.arm_strings().join(", "))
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
    /// Type parameters, each a type that isn't known here. One might be any
    /// of the rest of the set, or none of it.
    params: BTreeSet<TyParam>,
    /// Types that go by a type parameter, which are no more known here than
    /// the parameter is.
    matches: BTreeSet<MatchTy>,
}

impl TySet {
    fn is_empty(&self) -> bool {
        self.prims == 0
            && self.lits.is_empty()
            && self.forms.is_empty()
            && self.array.is_none()
            && self.pair.is_none()
            && !self.is_open()
    }

    /// Whether the set has a member that isn't known here: a type parameter,
    /// or a type that goes by one.
    fn is_open(&self) -> bool {
        !self.params.is_empty() || !self.matches.is_empty()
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
            (Some(a), Some(b)) => Some(Box::new(ArrayTy {
                kinds: a.kinds | b.kinds,
                elem: a.elem.union(&b.elem),
                // Arrays of two keys are of any kind.
                key: a.key.clone().filter(|x| Some(x) == b.key.as_ref()),
            })),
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
            params: self.params.union(&other.params).cloned().collect(),
            matches: self.matches.union(&other.matches).cloned().collect(),
        }
        .normalized()
    }

    fn intersect(&self, other: &Self) -> Self {
        let forms = self.forms & other.forms;
        let array = match (&self.array, &other.array) {
            (Some(a), Some(b)) if !(a.kinds & b.kinds).is_empty() => Some(Box::new(ArrayTy {
                kinds: a.kinds & b.kinds,
                elem: a.elem.intersect(&b.elem),
                key: a.key.clone().or_else(|| b.key.clone()),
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

        // A parameter might be anything that the other side has, and is
        // nothing that isn't of the parameter: it stays, in place of what the
        // two have in common.
        let kept = |a: &Self, b: &Self| if b.is_empty() { None } else { Some(a.params.clone()) };
        let params = kept(self, other).into_iter().chain(kept(other, self)).flatten().collect();
        let kept = |a: &Self, b: &Self| if b.is_empty() { None } else { Some(a.matches.clone()) };
        let matches = kept(self, other).into_iter().chain(kept(other, self)).flatten().collect();

        Self { prims: self.prims & other.prims, lits, forms, array, pair, func, params, matches }
            .normalized()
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
                .map(|kinds| Box::new(ArrayTy { kinds, elem: a.elem.clone(), key: a.key.clone() })),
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
            // A parameter takes nothing out that is known of, and is taken
            // out by itself alone.
            params: self.params.difference(&other.params).cloned().collect(),
            matches: self.matches.difference(&other.matches).cloned().collect(),
        }
    }

    fn overlaps(&self, other: &Self) -> bool {
        self.prims & other.prims != 0
            || self.lits.iter().any(|x| other.has_lit(x))
            || other.lits.iter().any(|x| self.has_lit(x))
            || !(self.forms & other.forms).is_empty()
            || self.array.iter().zip(&other.array).any(|(a, b)| !(a.kinds & b.kinds).is_empty())
            || self.pair.iter().zip(&other.pair).any(|(a, b)| a.overlaps(b))
            // A parameter might be anything that the other side has.
            || self.is_open() && !other.is_empty()
            || other.is_open() && !self.is_empty()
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
        let mut parts = self.params.iter().map(|x| x.name.to_string()).collect::<Vec<_>>();

        for (flag, name) in [
            (Prim::Bool as u8, "bool"),
            (Prim::Number as u8, "number"),
            (Prim::String as u8, "string"),
        ] {
            if self.prims & flag != 0 {
                parts.push(name.to_string());
            }
        }
        parts.extend(lit_parts(&self.lits));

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
        parts.extend(self.matches.iter().map(MatchTy::to_string));

        parts
    }
}

/// The literals of a union as they show: the numbers in their order, with
/// the whole numbers that are in a row as the range of them, `0..19`.
fn lit_parts(lits: &BTreeSet<Lit>) -> Vec<String> {
    let number = |x: &Lit| match x {
        Lit::Number(x) => Some(f64::from_bits(*x)),
        _ => None,
    };
    let numbers = lits.iter().filter_map(number).sorted_by(f64::total_cmp).collect_vec();
    let show = |x: f64| Lit::Number(x.to_bits()).to_string();

    let mut ranges = vec![];
    let mut start = 0;
    while start < numbers.len() {
        let is_next = |i: usize| numbers[i].fract() == 0.0 && numbers[i + 1] == numbers[i] + 1.0;
        let end = (start..numbers.len() - 1).find(|x| !is_next(*x)).unwrap_or(numbers.len() - 1);
        if end - start + 1 >= MIN_RANGE_LEN {
            ranges.push(format!("{}..{}", show(numbers[start]), show(numbers[end])));
        } else {
            ranges.extend(numbers[start..=end].iter().map(|x| show(*x)));
        }
        start = end + 1;
    }

    let rest = |x: &&Lit| !matches!(x, Lit::Number(_));
    let (bools, strings): (Vec<_>, Vec<_>) =
        lits.iter().filter(rest).partition(|x| matches!(x, Lit::Bool(_)));
    let shown = |x: Vec<&Lit>| x.into_iter().map(Lit::to_string).collect_vec();
    [shown(bools), ranges, shown(strings)].concat()
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ArrayTy {
    pub kinds: ArrayKinds,
    pub elem: Ty,
    /// The type parameter that stands for the key type, and with it for the
    /// kind, of an array in a generic signature: a call that binds it to
    /// the kind of one array makes the others of that kind. The kinds are
    /// then the ones that it can be bound to.
    pub key: Option<TyParam>,
}

impl fmt::Display for ArrayTy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if let Some(key) = &self.key {
            write!(f, "map<{}, {}>", key.name, self.elem)
        } else if self.kinds == ArrayKinds::ALL && self.elem.is_any() {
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

/// The signature of a function: of a value that is one, and of a function
/// that is declared.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct FunctionSignature {
    /// The type parameters that the signature is written with. A call has
    /// its own type for each.
    pub generics: Vec<TyParam>,
    pub params: Vec<Param>,
    /// What takes every argument after the ones that `params` take, if the
    /// function takes any number of them.
    pub rest: Option<Ty>,
    pub ret: Ty,
}

/// A parameter of a function, which takes one argument.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Param {
    pub ty: Ty,
    /// Whether a call can leave it out.
    pub optional: bool,
}

impl Param {
    pub fn required(ty: Ty) -> Self {
        Self { ty, optional: false }
    }
}

impl FunctionSignature {
    /// The signature of a function that takes an argument for each of some
    /// types, and has no type parameters.
    pub fn new(params: Vec<Ty>, ret: Ty) -> Self {
        let params = params.into_iter().map(Param::required).collect();
        Self { generics: vec![], params, rest: None, ret }
    }

    /// The type of the parameter that the argument at a position goes to,
    /// where each argument before it goes to a parameter of its own.
    pub fn at(&self, index: usize) -> Option<&Ty> {
        self.params.get(index).map(|x| &x.ty).or(self.rest.as_ref())
    }

    fn has_params(&self) -> bool {
        let tys = self.params.iter().map(|x| &x.ty).chain(&self.rest);
        self.ret.has_params() || tys.into_iter().any(Ty::has_params)
    }

    /// The signature with each type parameter as what `arg_of` has for it,
    /// which is then no parameter of the signature anymore.
    fn subst(&self, arg_of: &dyn Fn(&TyParam) -> Option<TyArg>) -> Self {
        let param = |x: &Param| Param { ty: x.ty.subst(arg_of), optional: x.optional };
        Self {
            generics: self.generics.iter().filter(|x| arg_of(x).is_none()).cloned().collect(),
            params: self.params.iter().map(param).collect(),
            rest: self.rest.as_ref().map(|x| x.subst(arg_of)),
            ret: self.ret.subst(arg_of),
        }
    }

    fn merge(&self, other: &Self, ret: Ty, f: impl Fn(&Ty, &Ty) -> Ty) -> Self {
        // What only one of the two has is as it is there.
        let both = |a: Option<&Ty>, b: Option<&Ty>| match (a, b) {
            (Some(a), Some(b)) => Some(f(a, b)),
            (x, None) | (None, x) => x.cloned(),
        };
        let param = |i: usize| {
            let optional = |x: &Self| x.params.get(i).is_some_and(|x| x.optional);
            let ty = both(self.at(i), other.at(i))?;
            Some(Param { ty, optional: optional(self) || optional(other) })
        };
        let params = (0..self.params.len().max(other.params.len())).filter_map(param).collect();
        let others = other.generics.iter().filter(|x| !self.generics.contains(x));
        let generics = self.generics.iter().chain(others).cloned().collect();

        Self { generics, params, rest: both(self.rest.as_ref(), other.rest.as_ref()), ret }
    }

    fn union(&self, other: &Self) -> Self {
        self.merge(other, self.ret.union(&other.ret), Ty::union)
    }

    fn intersect(&self, other: &Self) -> Self {
        self.merge(other, self.ret.intersect(&other.ret), Ty::intersect)
    }

    /// The type parameters and the parameters of the signature, as they are
    /// after the name of its function: `<T>(array<T>, number?, T...)`.
    fn generics_params_string(&self) -> String {
        // A bound is the values that the function takes, and shows every
        // one.
        let generic = |x: &TyParam| match &x.bound {
            Ty::Any => x.name.to_string(),
            bound => format!("{}: {bound:#}", x.name),
        };
        let generics = match self.generics.as_slice() {
            [] => String::new(),
            generics => format!("<{}>", generics.iter().map(generic).join(", ")),
        };

        // A `?` after a parameter says that a call can leave it out. That
        // one takes nothing is not shown, as every one does that can hold
        // it, and a type that still ends with a `?` of its own, like a
        // function that returns one, is in parentheses.
        let ty = |x: &Ty| match x.kind().to_string() {
            x if x.ends_with('?') => format!("({x})"),
            x => x,
        };
        let param = |x: &Param| format!("{}{}", ty(&x.ty), if x.optional { "?" } else { "" });
        let rest = self.rest.iter().map(|x| format!("{}...", ty(x)));
        format!("{generics}({})", self.params.iter().map(param).chain(rest).join(", "))
    }

    /// The signature after the name of its function: `<T>(array<T>) -> T`.
    fn generics_params_ret_string(&self) -> String {
        let params = self.generics_params_string();
        if self.ret == Ty::void() { params } else { format!("{params} -> {}", self.ret) }
    }

    /// The signature as the declaration of a function of a name. Where that
    /// is longer than a line, a `match` that the function returns has a line
    /// for each arm.
    fn declaration(&self, name: &str) -> String {
        let line = format!("fn {name}{}", self.generics_params_ret_string());
        match self.ret.as_match() {
            Some(x) if line.chars().count() > MAX_DECLARATION_WIDTH => {
                format!("fn {name}{} -> {}", self.generics_params_string(), x.lines())
            }
            _ => line,
        }
    }
}

impl fmt::Display for FunctionSignature {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "fn{}", self.generics_params_ret_string())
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
        let lambda = Ty::func(FunctionSignature::new(vec![], Ty::number()));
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
        let lambda = Ty::func(FunctionSignature::new(vec![], Ty::number()));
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
        // Every other number, which no range stands for.
        let lits = |n: usize| {
            (1..=n).fold(Ty::never(), |acc, x| acc.union(&Ty::number_lit(x as f64 * 2.0)))
        };
        assert_eq!(MAX_UNION_PARTS, 4);
        assert_eq!(lits(4).to_string(), "2 | 4 | 6 | 8");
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
        let lambda = Ty::func(FunctionSignature::new(vec![], Ty::number()));
        let other = Ty::func(FunctionSignature::new(vec![], Ty::string()));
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

    fn param(name: &str) -> TyParam {
        TyParam { owner: ParamOwner::Command("f".into()), name: name.into(), bound: Ty::Any }
    }

    fn arg(ty: Ty, kinds: Option<ArrayKinds>) -> TyArg {
        TyArg { matched: ty.clone(), ty, kinds }
    }

    #[test]
    fn a_type_parameter_might_be_anything() {
        let t = Ty::param(param("T"));
        // No value is proven not to be one of it, and none of it is proven
        // not to be of a type.
        for ty in [Ty::number(), Ty::string(), Ty::ref_(), Ty::array(Ty::Any), Ty::none()] {
            assert!(t.overlaps(&ty) && ty.overlaps(&t), "{ty}");
            assert!(t.reaches(&ty, Target::Value) && ty.reaches(&t, Target::Value), "{ty}");
            assert!(t.reaches(&ty, Target::Variable) && ty.reaches(&t, Target::Variable), "{ty}");
            assert!(!t.intersect(&ty).is_never() && !ty.intersect(&t).is_never(), "{ty}");
        }
        assert!(!t.overlaps(&Ty::never()) && t.intersect(&Ty::never()).is_never());
        assert!(!t.is_never() && !t.is_nothing() && !t.is_any() && !t.is_form());
        // The same goes for the elements of an array.
        let array = Ty::array(t.clone());
        assert!(array.reaches(&Ty::array(Ty::number()), Target::Value));
        assert!(Ty::array(Ty::number()).reaches(&array, Target::Value));
    }

    #[test]
    fn a_type_parameter_stays_where_nothing_is_known_to_take_it_out() {
        let t = Ty::param(param("T"));
        let or_number = t.union(&Ty::number());
        assert_eq!(or_number.diff(&Ty::number()), t);
        assert_eq!(or_number.diff(&t), Ty::number());
        assert_eq!(t.diff(&Ty::number()), t);
        assert_eq!(Ty::number().diff(&t), Ty::number());
        // Another parameter is another type.
        assert_eq!(t.diff(&Ty::param(param("U"))), t);
        assert!(t.is_subset(&t) && t.is_subset(&Ty::Any));
        assert!(!Ty::number().is_subset(&t) && !t.is_subset(&Ty::number()));

        // What it has in common with a type is of the parameter.
        assert_eq!(t.intersect(&Ty::number()), t);
        assert_eq!(or_number.intersect(&Ty::string()), t);
        assert_eq!(or_number.intersect(&Ty::number()), or_number);
    }

    #[test]
    fn two_functions_have_a_parameter_each() {
        let other = TyParam { owner: ParamOwner::Command("g".into()), ..param("T") };
        assert_ne!(Ty::param(param("T")), Ty::param(other.clone()));
        assert_eq!(Ty::param(param("T")).union(&Ty::param(other)).params().count(), 2);
    }

    #[test]
    fn a_call_has_a_type_for_each_parameter() {
        let (t, k) = (param("T"), param("K"));
        let number = |x: &TyParam| (*x.name == *"T").then(|| arg(Ty::number(), None));
        let ty = Ty::array(Ty::param(t.clone()).union(&Ty::string()));
        assert_eq!(ty.subst(&number), Ty::array(Ty::number().union(&Ty::string())));
        assert_eq!(Ty::param(t.clone()).as_param(), Some(&t));
        assert_eq!(ty.as_param(), None);
        // One that the call has nothing for stays.
        assert_eq!(Ty::param(k.clone()).subst(&number), Ty::param(k.clone()));

        // The key of an array is the kind that the call has for it.
        let keyed = Ty::keyed(k.clone(), Ty::param(t.clone()));
        let string_map = |x: &TyParam| {
            let kinds = (*x.name == *"K").then_some(ArrayKinds::STRING_MAP);
            Some(arg(Ty::number(), kinds))
        };
        assert_eq!(keyed.subst(&string_map), Ty::string_map(Ty::number()));
        assert!(keyed.has_params() && !keyed.subst(&string_map).has_params());
        assert_eq!(keyed.subst(&number), Ty::keyed(k, Ty::number()));

        let pair = Ty::pair(Ty::param(t.clone()), Ty::param(t.clone()));
        assert_eq!(pair.subst(&number), Ty::pair(Ty::number(), Ty::number()));
    }

    #[test]
    fn a_parameter_that_no_call_has_a_type_for_is_its_bound() {
        let bounded = TyParam { bound: Ty::number(), ..param("T") };
        assert_eq!(Ty::param(bounded.clone()).erased(), Ty::number());
        assert_eq!(Ty::param(param("T")).erased(), Ty::Any);
        assert_eq!(Ty::array(Ty::param(bounded)).erased(), Ty::array(Ty::number()));
        assert_eq!(Ty::keyed(param("K"), Ty::Any).erased(), Ty::any_array());
        assert_eq!(Ty::param(param("T")).union(&Ty::string()).erased(), Ty::Any);
    }

    #[test]
    fn a_generic_signature_names_its_parameters() {
        let t = param("T");
        let bounded = TyParam { bound: Ty::number().union(&Ty::string()), ..param("U") };
        let sig = FunctionSignature {
            generics: vec![t.clone(), bounded.clone()],
            ..FunctionSignature::new(
                vec![Ty::array(Ty::param(t.clone())), Ty::param(bounded)],
                Ty::param(t.clone()),
            )
        };
        let sig = Ty::func(sig);
        assert_eq!(sig.to_string_with_name("f"), "fn f<T, U: number | string>(array<T>, U) -> T");
        // It has none left where each is its bound.
        assert_eq!(sig.erased().to_string(), "fn(array<any>, number | string) -> any");
        assert_eq!(Ty::param(t.clone()).union(&Ty::string()).to_string(), "T | string");
        assert_eq!(Ty::keyed(param("K"), Ty::param(t)).to_string(), "map<K, T>");
    }

    /// `match K { "a" => number, "b" => string, _ => bool }`, on a `K` that
    /// is a string.
    fn by_key() -> (TyParam, Ty) {
        let k = TyParam { bound: Ty::string(), ..param("K") };
        let arms = vec![
            (Ty::string_lit("a"), Ty::number()),
            (Ty::string_lit("b"), Ty::string()),
            (Ty::Any, Ty::bool_()),
        ];
        (k.clone(), Ty::matching(k, arms))
    }

    /// The type at a call that passes a value of a type for each parameter.
    fn of(ty: &Ty, passed: Ty) -> Ty {
        ty.subst(&|_| Some(TyArg { ty: passed.widened(), kinds: None, matched: passed.clone() }))
    }

    #[test]
    fn a_type_that_goes_by_a_parameter_is_the_arm_of_what_the_parameter_is() {
        let (_, ty) = by_key();
        assert_eq!(of(&ty, Ty::string_lit("a")), Ty::number());
        assert_eq!(of(&ty, Ty::string_lit("b")), Ty::string());
        assert_eq!(of(&ty, Ty::string_lit("c")), Ty::bool_());
        // What might be of several arms is the union of them, in the order
        // that they are tried in.
        let a_or_c = Ty::string_lit("a").union(&Ty::string_lit("c"));
        assert_eq!(of(&ty, a_or_c), Ty::number().union(&Ty::bool_()));
        let all = Ty::number().union(&Ty::string()).union(&Ty::bool_());
        assert_eq!(of(&ty, Ty::string()), all);
        assert_eq!(of(&ty, Ty::Any), all);
        // That the value might be nothing says nothing of its arm.
        assert_eq!(of(&ty, Ty::string_lit("a").union(&Ty::none())), Ty::number());
    }

    #[test]
    fn what_the_parameter_cannot_be_is_of_no_arm() {
        let (_, ty) = by_key();
        let all = Ty::number().union(&Ty::string()).union(&Ty::bool_());
        assert_eq!(of(&ty, Ty::number_lit(1.0)), all);
        assert_eq!(of(&ty, Ty::none()), all);
        assert_eq!(of(&ty, Ty::never()), all);
    }

    #[test]
    fn no_arm_is_reached_after_one_that_takes_what_is_left() {
        let arms = vec![
            (Ty::number(), Ty::number_lit(1.0)),
            (Ty::number().union(&Ty::string()), Ty::number_lit(2.0)),
            (Ty::Any, Ty::number_lit(3.0)),
        ];
        let ty = Ty::matching(param("T"), arms);
        let (one, two, three) = (Ty::number_lit(1.0), Ty::number_lit(2.0), Ty::number_lit(3.0));
        assert_eq!(of(&ty, Ty::number_lit(5.0)), one);
        assert_eq!(of(&ty, Ty::string()), two);
        assert_eq!(of(&ty, Ty::number().union(&Ty::string())), one.union(&two));
        assert_eq!(of(&ty, Ty::ref_()), three);
        assert_eq!(of(&ty, Ty::Any), one.union(&two).union(&three));
    }

    #[test]
    fn a_type_that_goes_by_a_parameter_is_unknown_where_the_parameter_is() {
        let (k, ty) = by_key();
        assert!(ty.is_open() && ty.has_params() && !ty.is_never());
        assert!(ty.as_param().is_none());
        // It might be anything, and nothing is known to be it.
        assert!(ty.overlaps(&Ty::ref_()) && Ty::ref_().overlaps(&ty));
        assert!(!Ty::number().is_subset(&ty));
        assert!(ty.diff(&Ty::number()) == ty && ty.diff(&ty).is_never());
        assert_eq!(ty.intersect(&Ty::ref_()), ty);
        assert!(ty.reaches(&Ty::ref_(), Target::Value));
        assert_eq!(ty.union(&Ty::number()).without_params(), Ty::number());

        // A call that says nothing of the parameter leaves it, and no call
        // at all leaves all that its arms are.
        assert_eq!(ty.subst(&|_| None), ty);
        assert_eq!(ty.erased(), Ty::number().union(&Ty::string()).union(&Ty::bool_()));
        assert_eq!(k.bound, Ty::string());
    }

    #[test]
    fn an_arm_has_the_parameters_that_it_is_written_with() {
        let (k, v) = (param("K"), param("V"));
        let arms =
            vec![(Ty::number(), Ty::array(Ty::param(v.clone()))), (Ty::Any, Ty::param(v.clone()))];
        let ty = Ty::matching(k.clone(), arms);
        let args = |key: Option<Ty>| {
            move |x: &TyParam| match &*x.name {
                "K" => key.clone().map(|x| arg(x, None)),
                _ => Some(arg(Ty::string(), None)),
            }
        };
        assert_eq!(ty.subst(&args(Some(Ty::number()))), Ty::array(Ty::string()));
        assert_eq!(ty.subst(&args(Some(Ty::string()))), Ty::string());
        // The other parameters are what they are in an arm that isn't
        // chosen yet.
        let arms = vec![(Ty::number(), Ty::array(Ty::string())), (Ty::Any, Ty::string())];
        assert_eq!(ty.subst(&args(None)), Ty::matching(k, arms));
    }

    #[test]
    fn a_bound_and_a_pattern_show_every_value_of_theirs() {
        // The even numbers below a limit, which no range stands for.
        let evens = |x: u8| {
            let lit = |x: u8| Ty::number_lit(f64::from(x));
            (0..x).step_by(2).map(lit).fold(Ty::never(), |acc, x| acc.union(&x))
        };
        let s = TyParam { bound: evens(12), ..param("S") };
        let arms = vec![(evens(10), evens(10)), (Ty::Any, Ty::string())];
        let sig = FunctionSignature {
            generics: vec![s.clone()],
            ..FunctionSignature::new(vec![Ty::param(s.clone())], Ty::matching(s, arms))
        };
        // What an arm is of is a type like any other, which a long union
        // shortens.
        assert_eq!(
            Ty::func(sig).to_string(),
            "fn<S: 0 | 2 | 4 | 6 | 8 | 10>(S) -> match S { 0 | 2 | 4 | 6 | 8 => number, _ => \
             string }"
        );
        assert_eq!(evens(12).to_string(), "number");
    }

    #[test]
    fn whole_numbers_in_a_row_show_as_the_range_of_them() {
        let lits = |x: &[f64]| x.iter().fold(Ty::never(), |acc, x| acc.union(&Ty::number_lit(*x)));
        assert_eq!(lits(&[0.0, 1.0, 2.0]).to_string(), "0..2");
        assert_eq!(lits(&[1.0, 2.0]).to_string(), "1 | 2");
        assert_eq!(lits(&[-1.0, 0.0, 1.0, 5.0, 7.0, 8.0, 9.0]).to_string(), "-1..1 | 5 | 7..9");
        assert_eq!(lits(&[0.5, 1.5, 2.5]).to_string(), "0.5 | 1.5 | 2.5");
        // A range is one part of a union, however many numbers it is of.
        let slots = (0..20).map(f64::from).collect_vec();
        let ty = lits(&slots).union(&Ty::string_lit("a")).union(&Ty::bool_lit(true));
        assert_eq!(ty.to_string(), "true | 0..19 | \"a\"");
        assert_eq!(ty.or_nothing().to_string(), "true | 0..19 | \"a\" | none");
    }

    #[test]
    fn a_signature_marks_the_parameters_that_a_call_can_leave_out() {
        let sig = FunctionSignature {
            generics: vec![],
            params: vec![Param::required(Ty::ref_()), Param { ty: Ty::number(), optional: true }],
            rest: Some(Ty::string()),
            ret: Ty::void(),
        };
        assert_eq!(sig.to_string(), "fn(ref, number?, string...)");
        assert_eq!(sig.at(1), Some(&Ty::number()));
        assert_eq!(sig.at(2), Some(&Ty::string()));
        assert_eq!(sig.at(9), Some(&Ty::string()));
        assert_eq!(FunctionSignature::new(vec![Ty::ref_()], Ty::void()).at(1), None);

        // That a parameter takes nothing is not shown, so that its `?` is
        // of nothing else. A function that returns nothing ends with one of
        // its own.
        let nullable = Ty::ref_().or_nothing();
        let callback = Ty::func(FunctionSignature::new(vec![], nullable.clone()));
        let sig = FunctionSignature {
            params: vec![
                Param::required(nullable.clone()),
                Param { ty: nullable, optional: true },
                Param { ty: callback, optional: true },
            ],
            ..sig
        };
        assert_eq!(sig.to_string(), "fn(ref, ref?, (fn() -> ref?)?, string...)");
    }

    #[test]
    fn two_signatures_are_one_with_the_parameters_of_both() {
        let optional = |ty| Param { ty, optional: true };
        let a = FunctionSignature {
            params: vec![Param::required(Ty::number()), optional(Ty::string())],
            ..FunctionSignature::new(vec![], Ty::number())
        };
        let b = FunctionSignature {
            rest: Some(Ty::bool_()),
            ..FunctionSignature::new(vec![Ty::string()], Ty::string())
        };
        let union = Ty::func(a).union(&Ty::func(b));
        // What takes the rest of one is at each parameter of the other.
        assert_eq!(
            union.to_string(),
            "fn(number | string, bool | string?, bool...) -> number | string"
        );
    }

    #[test]
    fn a_long_declaration_has_a_line_for_each_arm_of_what_it_returns() {
        let (k, ty) = by_key();
        let sig = |ret: Ty| FunctionSignature {
            generics: vec![k.clone()],
            ..FunctionSignature::new(vec![Ty::param(k.clone())], ret)
        };
        let name = "AFunctionWithANameThatIsLong";
        assert_eq!(
            Ty::func(sig(ty.clone())).to_string_with_name(name),
            "fn AFunctionWithANameThatIsLong<K: string>(K) -> match K {\n    \"a\" => number,\n    \
             \"b\" => string,\n    _ => bool,\n}"
        );
        // Only what the function returns is on lines of its own, and only
        // where it goes by a parameter and is nothing else.
        let or_number = ty.union(&Ty::ref_());
        assert_eq!(Ty::func(sig(or_number)).to_string_with_name(name).lines().count(), 1);
        assert_eq!(Ty::func(sig(ty.clone())).to_string().lines().count(), 1);
        assert_eq!(Ty::array(ty).to_string_with_name(name).lines().count(), 1);
    }

    #[test]
    fn a_type_that_goes_by_a_parameter_shows_its_arms() {
        let (k, ty) = by_key();
        assert_eq!(ty.to_string(), r#"match K { "a" => number, "b" => string, _ => bool }"#);
        let sig = FunctionSignature {
            generics: vec![k.clone()],
            ..FunctionSignature::new(vec![Ty::param(k)], ty)
        };
        assert_eq!(
            Ty::func(sig).to_string_with_name("f"),
            r#"fn f<K: string>(K) -> match K { "a" => number, "b" => string, _ => bool }"#
        );
    }

    #[test]
    fn a_parameter_is_no_number_that_a_ref_variable_takes_for_a_form() {
        let t = Ty::param(param("T"));
        assert_eq!(t.stored_in_ref(), t);
        assert_eq!(t.union(&Ty::number()).stored_in_ref(), t.union(&Ty::ref_().or_nothing()));
        assert_eq!(t.widened(), t);
    }
}
