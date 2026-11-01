use std::{collections::HashMap, fmt};

use itertools::{EitherOrBoth, Itertools};

use super::{FileId, NameId, VarDeclType};
use crate::game_data::{FormSet, FormType, GlobalsDatabaseId};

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

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Symbol {
    /// Symbol with local definition, including globally available ones defined
    /// in script files.
    Local(FileId, NameId),
    /// Symbol without an accessible definition (GECK global variables, inferred
    /// globals).
    Global(GlobalsDatabaseId, String),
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

    pub fn void() -> Self {
        Self::prim(Prim::Void as u8)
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

    pub fn map(key: Ty, elem: Ty) -> Self {
        Self::Set(TySet { array: Some(Box::new(ArrayTy { key, elem })), ..Default::default() })
    }

    pub fn array(elem: Ty) -> Self {
        Self::map(Self::number(), elem)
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

    pub fn as_array(&self) -> Option<&ArrayTy> {
        match self {
            Self::Set(x) => x.array.as_deref(),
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
        matches!(self, Self::Set(x) if !x.forms.is_empty() && x.prims == 0 && x.array.is_none())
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

    pub fn reaches(&self, target: &Self, kind: Target) -> bool {
        if self.is_any() || self.is_never() || target.is_any() || target.is_never() {
            return true;
        }
        // Any value is valid as a condition, and bool params are conditions.
        if *target == Self::bool_() || self.overlaps(target) {
            return true;
        }
        let numeric = Self::number().union(&Self::bool_());
        self.overlaps(&numeric)
            && (target.overlaps(&numeric)
                || (kind == Target::Variable && target.overlaps(&Self::ref_())))
    }

    pub fn without_elements(&self) -> Self {
        match self {
            Self::Set(x) if x.array.is_some() => {
                let key = x.array.as_ref().map_or(Self::Any, |x| x.key.clone());
                let mut set = x.clone();
                set.array = Some(Box::new(ArrayTy { key, elem: Self::Any }));
                Self::Set(set)
            }
            x => x.clone(),
        }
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
            VarDeclType::Ref => Ty::ref_(),
            VarDeclType::String => Ty::string(),
            VarDeclType::Array => Ty::map(Ty::Any, Ty::Any),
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

        let mut parts = vec![];

        for (flag, name) in
            [(Prim::Bool, "bool"), (Prim::Number, "number"), (Prim::String, "string")]
        {
            if set.prims & (flag as u8) != 0 {
                parts.push(name.to_string());
            }
        }

        // In a union the signature is in parentheses, so that its return type
        // ends where it does.
        match &set.func {
            Some(sig) if set.is_only_func() => parts.push(sig.to_string()),
            Some(sig) => parts.push(format!("({sig})")),
            None => (),
        }

        let forms = if set.func.is_some() {
            set.forms - FormSet::from_arr(&[FormType::SCPT])
        } else {
            set.forms
        };

        let mut names = forms.names();
        let others = parts.len() + usize::from(set.array.is_some());
        if others + names.len() > MAX_UNION_PARTS && !names.is_empty() {
            names = vec![forms.ancestor().to_string()];
        }

        parts.extend(names);
        if let Some(array) = &set.array {
            parts.push(array.to_string());
        }

        let string = parts.join(" | ");

        match (set.prims & (Prim::Void as u8) != 0, parts.len()) {
            (false, _) => f.write_str(&string),
            (true, 0) => f.write_str("void"),
            (true, 1) => write!(f, "{string}?"),
            (true, _) => write!(f, "{string} | void"),
        }
    }
}

#[derive(strum::VariantArray)]
#[repr(u8)]
pub enum Prim {
    Void = 1 << 0,
    Bool = 1 << 1,
    Number = 1 << 2,
    String = 1 << 3,
}

#[derive(Debug, Clone, Default, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct TySet {
    prims: u8,
    forms: FormSet,
    array: Option<Box<ArrayTy>>,
    func: Option<Box<FunctionSignature>>,
}

impl TySet {
    fn is_empty(&self) -> bool {
        self.prims == 0 && self.forms.is_empty() && self.array.is_none()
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
                Some(Box::new(ArrayTy { key: a.key.union(&b.key), elem: a.elem.union(&b.elem) }))
            }
            (x, None) | (None, x) => x.clone(),
        };

        let func = match (&self.func, &other.func) {
            _ if self.has_any_script() || other.has_any_script() => None,
            (Some(a), Some(b)) => Some(Box::new(a.union(b))),
            (x, None) | (None, x) => x.clone(),
        };

        Self { prims: self.prims | other.prims, forms: self.forms | other.forms, array, func }
    }

    fn intersect(&self, other: &Self) -> Self {
        let forms = self.forms & other.forms;
        let array = match (&self.array, &other.array) {
            (Some(a), Some(b)) => Some(Box::new(ArrayTy {
                key: a.key.intersect(&b.key),
                elem: a.elem.intersect(&b.elem),
            })),
            _ => None,
        };

        let func = match (&self.func, &other.func) {
            _ if !forms.contains(FormType::SCPT) => None,
            (Some(a), Some(b)) => Some(Box::new(a.intersect(b))),
            (x, None) | (None, x) => x.clone(),
        };

        Self { prims: self.prims & other.prims, forms, array, func }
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
            (Some(a), Some(b)) if a.key.is_subset(&b.key) && a.elem.is_subset(&b.elem) => None,
            (x, _) => x.clone(),
        };

        Self {
            prims: self.prims & !other.prims,
            forms,
            array,
            func: self.func.clone().filter(|_| forms.contains(FormType::SCPT)),
        }
    }

    fn overlaps(&self, other: &Self) -> bool {
        self.prims & other.prims != 0
            || !(self.forms & other.forms).is_empty()
            || (self.array.is_some() && other.array.is_some())
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct ArrayTy {
    pub key: Ty,
    pub elem: Ty,
}

impl fmt::Display for ArrayTy {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        if self.key.is_any() && self.elem.is_any() {
            f.write_str("array")
        } else if self.key.is_any() || self.key == Ty::number() {
            write!(f, "array<{}>", self.elem)
        } else {
            write!(f, "map<{}, {}>", self.key, self.elem)
        }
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
mod test {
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
    fn set_algebra() {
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
    fn arrays_share_the_empty_array() {
        assert!(Ty::array(Ty::string()).overlaps(&Ty::array(Ty::number())));
        assert!(!Ty::array(Ty::string()).overlaps(&Ty::string()));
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
    fn display() {
        assert_eq!(Ty::ref_().to_string(), "ref");
        assert_eq!(actor().to_string(), "Actor");
        assert_eq!(Ty::array(Ty::string()).to_string(), "array<string>");
        assert_eq!(Ty::map(Ty::string(), Ty::number()).to_string(), "map<string, number>");
        assert_eq!(Ty::number().union(&Ty::void()).to_string(), "number?");
        assert_eq!(Ty::ref_().diff(&actor()).to_string(), "ref");
    }

    #[test]
    fn functions_in_unions_keep_the_other_members() {
        let lambda = Ty::func(FunctionSignature { ret: Ty::number(), params: vec![] });
        assert_eq!(lambda.to_string_with_name("f"), "fn f() -> number");

        let ty = lambda.union(&Ty::string());
        assert_eq!(ty.to_string(), "string | (fn() -> number)");
        assert_eq!(ty.to_string_with_name("f"), "string | (fn() -> number) f");
        assert_eq!(lambda.union(&Ty::void()).to_string(), "(fn() -> number)?");
        assert_eq!(lambda.union(&Ty::form(FormType::WEAP)).to_string(), "(fn() -> number) | WEAP");
    }

    #[test]
    fn large_form_unions_collapse_to_their_ancestor() {
        let ty = [FormType::WEAP, FormType::ARMO, FormType::AMMO, FormType::MISC, FormType::KEYM]
            .iter()
            .fold(Ty::never(), |acc, x| acc.union(&Ty::form(*x)));
        assert_eq!(ty.to_string(), "InventoryItem");
    }
}
