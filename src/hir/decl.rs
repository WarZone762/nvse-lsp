use std::{collections::HashMap, iter::Peekable, str::Chars, sync::Arc};

use strum::VariantArray;

use super::ty::{ArrayKinds, FunctionSignature, Ty};
use crate::game_data::{FormSet, FormType as FT, form_sets};

/// Where a declaration came from, and so how far it can be trusted.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum DeclSource {
    User,
    /// The generated JSON, which has known mistakes.
    Bundled,
    /// The hand-written tables in this file.
    Override,
}

impl DeclSource {
    /// Which of two sources an error resting on both should be blamed on.
    pub fn least_trusted(self, other: Self) -> Self {
        match (self, other) {
            (Self::Bundled, _) | (_, Self::Bundled) => Self::Bundled,
            (Self::Override, _) | (_, Self::Override) => Self::Override,
            (Self::User, Self::User) => Self::User,
        }
    }
}

/// A declared function. Generics and overloads only exist here, and are never
/// inferred for user functions.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FnDecl {
    pub name: String,
    pub overloads: Vec<Overload>,
    pub source: DeclSource,
    /// What the function can be called on, if it needs a calling reference.
    pub receiver: Option<Ty>,
    /// The position of the callee, for functions that call one.
    pub callee: Option<Callee>,
    pub guard: Option<Guard>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Callee {
    pub index: usize,
    /// The argument passed as the callee's first parameter.
    pub first_arg: usize,
    /// The call evaluates to what the callee returns.
    pub returns: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Overload {
    pub params: Vec<Param>,
    pub ret: TyPat,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Param {
    pub ty: TyPat,
    pub optional: bool,
    /// Takes every remaining argument.
    pub variadic: bool,
}

/// A type in a signature, which a call instantiates into constraints.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum TyPat {
    Ty(Ty),
    Var(u8),
    /// An array of these kinds.
    Array(ArrayKinds, Box<TyPat>),
    /// An array of any kind, whose key type the variable stands for. Returning
    /// it makes an array of the same kind.
    Keyed(u8, Box<TyPat>),
    Pair(Box<TyPat>, Box<TyPat>),
    Fn(Vec<TyPat>, Box<TyPat>),
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum GuardTarget {
    /// The reference the function is called on.
    Receiver,
    /// The first argument.
    Arg,
}

/// What a function proves about its target when it returns true or false.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Guard {
    /// True means the target is in the set, false means it isn't.
    Is { target: GuardTarget, set: FormSet },
    /// True means the target is outside the set, false means it's inside.
    IsNot { target: GuardTarget, set: FormSet },
    /// The function evaluates to a form type code.
    FormType,
}

/// What `GetType` comparing equal to a type code proves. `GetType` looks
/// through references to their base form, so a match says less than the code
/// suggests: `GetType(x) == 40` also holds for a placed weapon.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct FormTypeGuard {
    pub matches: FormSet,
    pub excludes: FormSet,
}

impl FormTypeGuard {
    pub fn new(code: u32, target: GuardTarget) -> Option<Self> {
        let base = *FORM_TYPE_CODES.get(code as usize)?;
        if form_sets::REFERENCE.contains(base?) {
            return None;
        }
        let base = FormSet::from_arr(&[base?]);

        let (refs, exact_refs) = if base == FormSet::from_arr(&[FT::NPC_]) {
            (FormSet::from_arr(&[FT::ACHR]), true)
        } else if base == FormSet::from_arr(&[FT::CREA]) {
            (FormSet::from_arr(&[FT::ACRE]), true)
        } else if base == FormSet::from_arr(&[FT::PROJ]) {
            (form_sets::PROJECTILE_REF, true)
        } else {
            (FormSet::from_arr(&[FT::REFR]), false)
        };
        let excluded_refs = if exact_refs { refs } else { FormSet::default() };

        Some(match target {
            GuardTarget::Arg => Self { matches: base | refs, excludes: base | excluded_refs },
            GuardTarget::Receiver => Self { matches: refs, excludes: excluded_refs },
        })
    }
}

/// Values of `GetType`, indexed by form type code. See `FormType` in NVSE's
/// `GameForms.h`.
const FORM_TYPE_CODES: &[Option<FT>] = &{
    macro_rules! code {
        (None) => {
            None
        };
        ($x:ident) => {
            Some(FT::$x)
        };
    }
    macro_rules! codes {
        ($($x:ident),* $(,)?) => { [$(code!($x)),*] };
    }
    codes!(
        None, None, None, GMST, TXST, MICN, GLOB, CLAS, FACT, HDPT, HAIR, EYES, RACE, SOUN, ASPC,
        None, MGEF, SCPT, LTEX, ENCH, SPEL, ACTI, TACT, TERM, ARMO, BOOK, None, CONT, DOOR, INGR,
        LIGH, MISC, STAT, SCOL, MSTT, PWAT, GRAS, TREE, None, FURN, WEAP, AMMO, NPC_, CREA, LVLC,
        LVLN, KEYM, ALCH, IDLM, NOTE, None, PROJ, LVLI, WTHR, CLMT, REGN, None, CELL, REFR, ACHR,
        ACRE, PMIS, PGRE, PBEA, PFLA, WRLD, None, NAVM, None, DIAL, INFO, QUST, IDLE, PACK, CSTY,
        LSCR, None, ANIO, WATR, EFSH, None, EXPL, DEBR, IMGS, IMAD, FLST, PERK, BPTD, ADDN, AVIF,
        RADS, CAMS, CPTH, VTYP, IPCT, IPDS, ARMA, ECZN, MESG, RGDL, DOBJ, LGTM, MUSC, IMOD, REPU,
        PCBE, RCPE, RCCT, CHIP, CSNO, LSCT, MSET, ALOC, CHAL, AMEF, CCRD, CMNY, CDCK, DEHY, HUNG,
        SLPD,
    )
};

/// Hand-written signatures, replacing what the JSON says about a function.
/// Repeating a name adds an overload, and overloads are tried in order.
/// `callee` as a return type means whatever the function passed in returns.
///
/// `array<T>` is a packed array, `map<number, T>` and `map<string, T>` are the
/// two kinds of map, and `arrayvar<T>` is any of them. In `map<K, V>`, a type
/// variable `K` also makes it any of them, and keeps the kind for the return.
const OVERRIDES: &[&str] = &[
    "Call(ref, any...) -> callee",
    "CallAfterFrames(number, ref, number?, any...) -> number",
    "CallAfterSeconds(number, ref, number?, any...) -> number",
    "CallForSeconds(number, ref, number?, any...) -> number",
    r#"ar_Construct("array") -> array<any>"#,
    r#"ar_Construct("map") -> map<number, any>"#,
    r#"ar_Construct("stringmap") -> map<string, any>"#,
    // Anything that isn't a map makes a packed array.
    "ar_Construct(string) -> array<any>",
    // The first key decides the kind, and later keys of another type are ignored.
    "ar_Map<V>(pair<number|bool, V>, pair<any, V>...) -> map<number, V>",
    "ar_Map<V>(pair<string, V>, pair<any, V>...) -> map<string, V>",
    "ar_Append<T>(array<T>, T) -> number",
    "ar_Insert<T>(array<T>, number, T) -> number",
    "ar_InsertRange<T>(array<T>, number, array<T>) -> number",
    "ar_Find<T>(T, arrayvar<T>, any?) -> number|string",
    "ar_List<T>(T...) -> array<T>",
    "ar_Init<T>(number, T) -> array<T>",
    "ar_Resize<T>(array<T>, number, T?) -> number",
    "ar_Keys<K, V>(map<K, V>) -> array<K>",
    "ar_Copy<K, V>(map<K, V>) -> map<K, V>",
    "ar_DeepCopy<K, V>(map<K, V>) -> map<K, V>",
    "ar_Sort<T>(arrayvar<T>, number?) -> array<T>",
    "ar_SortAlpha<T>(arrayvar<T>, number?) -> array<T>",
    "ar_CustomSort<T>(arrayvar<T>, fn(array<T>) -> bool, number?) -> array<T>",
    "ar_Filter<K, V>(map<K, V>, fn(map<string, V>) -> bool) -> map<K, V>",
    "ar_ForEach<V>(arrayvar<V>, fn(map<string, V>) -> any) -> number",
    "ar_Any<V>(arrayvar<V>, fn(map<string, V>) -> bool) -> bool",
    "ar_All<V>(arrayvar<V>, fn(map<string, V>) -> bool) -> bool",
    "ar_MapTo<K, V, R>(map<K, V>, fn(map<string, V>) -> R) -> map<K, R>",
    r#"TypeOf(number|bool) -> "Number""#,
    r#"TypeOf(string) -> "String""#,
    r#"TypeOf(ref) -> "Form""#,
    r#"TypeOf(array<any>) -> "Array"|"<Bad Array>""#,
    r#"TypeOf(map<number, any>) -> "Map"|"<Bad Array>""#,
    r#"TypeOf(map<string, any>) -> "StringMap"|"<Bad Array>""#,
    r#"TypeOf(any) -> "NULL""#,
    // Weapons only match the weapon slot, but armor can take it too, as Dead
    // Money's nvdlc01starletSkeleton does.
    "GetEquippedObject(5) -> WEAP|ARMO",
    "GetEquippedObject(0|1|2|3|4|6|7|8|9|10|11|12|13|14|15|16|17|18|19) -> ARMO",
    "GetEquippedWeaponRef() -> Reference",
];

/// Functions that only work on one kind of reference. The JSON only says
/// whether a function needs a reference at all.
const RECEIVERS: &[(&str, &str)] = &[
    ("AddPerk", "Actor"),
    ("AddSpell", "Actor"),
    ("EquipItem", "Actor"),
    ("EvaluatePackage", "Actor"),
    ("GetActorValue", "Actor"),
    ("GetBaseActorValue", "Actor"),
    ("GetDead", "Actor"),
    ("GetEquippedObject", "Actor"),
    ("GetInFaction", "Actor"),
    ("HasPerk", "Actor"),
    ("IsInCombat", "Actor"),
    ("KillActor", "Actor"),
    ("ModActorValue", "Actor"),
    ("RemovePerk", "Actor"),
    ("RemoveSpell", "Actor"),
    ("ResurrectActor", "Actor"),
    ("SetActorValue", "Actor"),
    ("StartCombat", "Actor"),
    ("StopCombat", "Actor"),
    ("UnequipItem", "Actor"),
];

/// Functions that test the type of a form.
fn guard(name: &str) -> Option<Guard> {
    use GuardTarget::*;

    Some(match name {
        "IsActor" => Guard::Is { target: Receiver, set: form_sets::ACTOR },
        "IsReference" => Guard::Is { target: Arg, set: form_sets::REFERENCE },
        "IsBaseForm" => Guard::IsNot { target: Arg, set: form_sets::REFERENCE },
        "GetType" => Guard::FormType,
        _ => return None,
    })
}

/// Commands that run a function, as listed in NVSE's type checker.
fn callee(name: &str) -> Option<Callee> {
    Some(match name {
        "Call" => Callee { index: 0, first_arg: 1, returns: true },
        "CallAfterFrames" | "CallAfterSeconds" | "CallForSeconds" => {
            Callee { index: 1, first_arg: 3, returns: false }
        }
        _ => return None,
    })
}

impl FnDecl {
    /// Fills in what the hand-written tables know about the function.
    pub fn apply_tables(&mut self) {
        self.guard = guard(&self.name);
        self.callee = callee(&self.name);
        if let Some((_, receiver)) = RECEIVERS.iter().find(|x| x.0 == self.name) {
            self.receiver = Some(named_ty(receiver).expect("invalid receiver type"));
        }
    }

    /// The function as a value. Generics read as `any`, and overloads as their
    /// union.
    pub fn ty(&self) -> Ty {
        let sig = self.overloads.iter().map(Overload::sig).reduce(|a, b| {
            let union = Ty::func(a).union(&Ty::func(b));
            union.as_func().expect("union of functions isn't a function").clone()
        });
        Ty::func(sig.unwrap_or(FunctionSignature { ret: Ty::Any, params: vec![] }))
    }
}

/// What a command returns of a type that it is declared to return. It might
/// be nothing where it is a form or an array: a command that has none to
/// return returns 0, which is no form and no array. The declarations don't
/// say which commands always have one, so that every one might have none.
///
/// A string that is returned is one, and a number in place of nothing is 0.
pub fn returned(ty: Ty) -> Ty {
    let numeric = Ty::number().union(&Ty::bool_());
    let is_held = !ty.is_any() && (!ty.form_set().is_empty() || ty.as_array().is_some());
    if is_held && !ty.overlaps(&numeric) { ty.union(&Ty::none()) } else { ty }
}

impl Overload {
    fn sig(&self) -> FunctionSignature {
        FunctionSignature {
            ret: returned(self.ret.erased()),
            params: self.params.iter().map(|x| x.ty.erased()).collect(),
        }
    }
}

impl TyPat {
    /// The type with its variables as `any`.
    pub fn erased(&self) -> Ty {
        match self {
            Self::Ty(x) => x.clone(),
            Self::Var(_) => Ty::Any,
            Self::Array(kinds, elem) => Ty::arrays(*kinds, elem.erased()),
            Self::Keyed(_, elem) => Ty::arrays(ArrayKinds::ALL, elem.erased()),
            Self::Pair(k, v) => Ty::pair(k.erased(), v.erased()),
            Self::Fn(params, ret) => Ty::func(FunctionSignature {
                ret: ret.erased(),
                params: params.iter().map(Self::erased).collect(),
            }),
        }
    }
}

/// The override table, with one entry per function.
pub fn overrides() -> Vec<FnDecl> {
    let mut decls: Vec<FnDecl> = vec![];
    for signature in OVERRIDES {
        let decl = parse_signature(signature)
            .unwrap_or_else(|| panic!("invalid override signature: {signature}"));
        match decls.iter_mut().find(|x| x.name == decl.name) {
            Some(x) => x.overloads.extend(decl.overloads),
            None => decls.push(decl),
        }
    }
    decls
}

/// The return type of an override that returns what its callee returns, which
/// is `any` until a call knows the callee.
const CALLEE_RET: &str = "callee";

fn parse_signature(text: &str) -> Option<FnDecl> {
    let mut p = SignatureParser { chars: text.chars().peekable(), vars: HashMap::new() };
    let name = p.ident();

    if p.eat('<') {
        loop {
            let var = p.ident();
            let index = p.vars.len() as u8;
            p.vars.insert(var, index);
            if !p.eat(',') {
                break;
            }
        }
        p.expect('>')?;
    }

    p.expect('(')?;
    let mut params = vec![];
    while !p.eat(')') {
        let ty = p.ty()?;
        let optional = p.eat('?');
        let variadic = p.eat('.') && p.eat('.') && p.eat('.');
        params.push(Param { ty, optional: optional || variadic, variadic });
        p.eat(',');
    }

    let ret = if p.eat('-') {
        p.expect('>')?;
        p.ty()?
    } else {
        TyPat::Ty(Ty::void())
    };

    Some(FnDecl {
        name,
        overloads: vec![Overload { params, ret }],
        source: DeclSource::Override,
        receiver: None,
        callee: None,
        guard: None,
    })
}

struct SignatureParser<'a> {
    chars: Peekable<Chars<'a>>,
    vars: HashMap<String, u8>,
}

impl SignatureParser<'_> {
    fn skip_spaces(&mut self) {
        while self.chars.next_if(|x| x.is_whitespace()).is_some() {}
    }

    fn eat(&mut self, c: char) -> bool {
        self.skip_spaces();
        self.chars.next_if_eq(&c).is_some()
    }

    fn expect(&mut self, c: char) -> Option<()> {
        self.eat(c).then_some(())
    }

    fn ident(&mut self) -> String {
        self.skip_spaces();
        let mut ident = String::new();
        while let Some(c) = self.chars.next_if(|x| x.is_alphanumeric() || *x == '_') {
            ident.push(c);
        }
        ident
    }

    fn ty(&mut self) -> Option<TyPat> {
        let first = self.ty_part()?;
        if !self.eat('|') {
            return Some(first);
        }
        let TyPat::Ty(mut ty) = first else { return None };
        loop {
            let TyPat::Ty(part) = self.ty_part()? else { return None };
            ty = ty.union(&part);
            if !self.eat('|') {
                return Some(TyPat::Ty(ty));
            }
        }
    }

    fn ty_part(&mut self) -> Option<TyPat> {
        if self.eat('"') {
            let mut text = String::new();
            while let Some(c) = self.chars.next_if(|x| *x != '"') {
                text.push(c);
            }
            self.expect('"')?;
            return Some(TyPat::Ty(Ty::string_lit(&text)));
        }

        let name = self.ident();
        if let Some(var) = self.vars.get(&name) {
            return Some(TyPat::Var(*var));
        }
        match name.as_str() {
            "fn" => {
                self.expect('(')?;
                let mut params = vec![];
                while !self.eat(')') {
                    params.push(self.ty()?);
                    self.eat(',');
                }
                self.expect('-')?;
                self.expect('>')?;
                Some(TyPat::Fn(params, Box::new(self.ty()?)))
            }
            "array" if self.eat('<') => {
                Some(TyPat::Array(ArrayKinds::ARRAY, Box::new(self.ty_end()?)))
            }
            "arrayvar" => {
                self.expect('<')?;
                Some(TyPat::Array(ArrayKinds::ALL, Box::new(self.ty_end()?)))
            }
            "map" => {
                self.expect('<')?;
                let key = self.ty()?;
                self.expect(',')?;
                let value = Box::new(self.ty_end()?);
                match key {
                    TyPat::Var(x) => Some(TyPat::Keyed(x, value)),
                    TyPat::Ty(key) => {
                        Some(TyPat::Array(ArrayKinds::for_key(&key) - ArrayKinds::ARRAY, value))
                    }
                    _ => None,
                }
            }
            "pair" => {
                self.expect('<')?;
                let key = self.ty()?;
                self.expect(',')?;
                Some(TyPat::Pair(Box::new(key), Box::new(self.ty_end()?)))
            }
            name => named_ty(name).map(TyPat::Ty),
        }
    }

    /// A type that closes a list of type arguments.
    fn ty_end(&mut self) -> Option<TyPat> {
        let ty = self.ty()?;
        self.expect('>')?;
        Some(ty)
    }
}

fn named_ty(name: &str) -> Option<Ty> {
    Some(match name {
        "any" | CALLEE_RET => Ty::Any,
        "bool" => Ty::bool_(),
        "number" => Ty::number(),
        "string" => Ty::string(),
        "void" => Ty::void(),
        "ref" => Ty::ref_(),
        "array" => Ty::any_array(),
        "true" => Ty::bool_lit(true),
        "false" => Ty::bool_lit(false),
        "Actor" => Ty::forms(form_sets::ACTOR),
        "Reference" => Ty::forms(form_sets::REFERENCE),
        name => match name.parse::<u32>() {
            Ok(x) => Ty::number_lit(f64::from(x)),
            Err(_) => Ty::form(*FT::VARIANTS.iter().find(|x| x.class_name() == name)?),
        },
    })
}

pub type FnDeclRef = Arc<FnDecl>;

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn overrides_parse() {
        assert!(!overrides().is_empty());
    }

    #[test]
    fn receivers_parse() {
        for (_, receiver) in RECEIVERS {
            assert!(named_ty(receiver).is_some());
        }
    }

    /// The tables go by a function's name, not its alias, and a name that
    /// matches nothing is silently ignored.
    #[test]
    fn tables_name_bundled_functions() {
        let mut db = crate::db::Database::new();
        db.load_functions();
        let is_bundled = |name: &str| {
            db.commands.get(&crate::db::fold_name(name)).is_some_and(|x| x.decl.name == name)
        };

        for (name, _) in RECEIVERS {
            assert!(is_bundled(name), "{name}");
        }
        for decl in overrides() {
            assert!(is_bundled(&decl.name), "{}", decl.name);
        }
    }

    #[test]
    fn generic_signatures_parse() {
        let decl = parse_signature("ar_Append<T>(array<T>, T) -> number").unwrap();
        let overload = &decl.overloads[0];
        assert_eq!(overload.params[1].ty, TyPat::Var(0));
        assert_eq!(overload.params[0].ty, TyPat::Array(ArrayKinds::ARRAY, Box::new(TyPat::Var(0))));
        assert_eq!(overload.ret, TyPat::Ty(Ty::number()));
    }

    fn param(signature: &str) -> Ty {
        parse_signature(signature).unwrap().overloads[0].params[0].ty.erased()
    }

    #[test]
    fn literals_parse_in_signatures() {
        assert_eq!(param(r#"Foo("StringMap")"#), Ty::string_lit("stringmap"));
        assert_eq!(param("Foo(5)"), Ty::number_lit(5.0));
        assert_eq!(param("Foo(true)"), Ty::bool_lit(true));
        assert_eq!(param(r#"Foo("a"|"b")"#), Ty::string_lit("a").union(&Ty::string_lit("b")));
        assert_eq!(param("Foo(WEAP|ARMO)"), Ty::form(FT::WEAP).union(&Ty::form(FT::ARMO)));
    }

    #[test]
    fn array_kinds_parse_in_signatures() {
        assert_eq!(param("Foo(array<any>)"), Ty::array(Ty::Any));
        assert_eq!(param("Foo(map<number, any>)"), Ty::map(Ty::Any));
        assert_eq!(param("Foo(map<string, any>)"), Ty::string_map(Ty::Any));
        assert_eq!(param("Foo(arrayvar<any>)"), Ty::any_array());
        assert_eq!(param("Foo(array)"), Ty::any_array());
        assert_eq!(param("Foo<K>(map<K, any>)"), Ty::any_array());
    }

    #[test]
    fn pairs_parse_in_signatures() {
        assert_eq!(param("Foo(pair<string, number>)"), Ty::pair(Ty::string(), Ty::number()));
    }

    #[test]
    fn optional_and_variadic_params_parse() {
        let decl = parse_signature("Foo(number?, any...)").unwrap();
        let params = &decl.overloads[0].params;
        assert!(params[0].optional && !params[0].variadic);
        assert!(params[1].optional && params[1].variadic);
    }

    #[test]
    fn get_type_codes_match_nvse() {
        for (code, ty) in [(0x08, FT::FACT), (0x18, FT::ARMO), (0x28, FT::WEAP), (0x2A, FT::NPC_)] {
            assert_eq!(FORM_TYPE_CODES[code], Some(ty));
        }
        for (code, ty) in [(0x3A, FT::REFR), (0x3D, FT::PMIS), (0x55, FT::FLST), (0x69, FT::PCBE)] {
            assert_eq!(FORM_TYPE_CODES[code], Some(ty));
        }
        assert_eq!(FORM_TYPE_CODES.len(), 0x79);
    }

    #[test]
    fn get_type_matches_placed_forms() {
        let guard = FormTypeGuard::new(0x28, GuardTarget::Arg).unwrap();
        assert!(guard.matches.contains(FT::WEAP));
        assert!(guard.matches.contains(FT::REFR));
        assert!(guard.excludes.contains(FT::WEAP));
        assert!(!guard.excludes.contains(FT::REFR));
    }

    #[test]
    fn get_type_on_a_receiver_only_says_what_the_reference_is() {
        let guard = FormTypeGuard::new(0x2A, GuardTarget::Receiver).unwrap();
        assert_eq!(guard.matches, FormSet::from_arr(&[FT::ACHR]));
        assert_eq!(guard.excludes, FormSet::from_arr(&[FT::ACHR]));
        let guard = FormTypeGuard::new(0x28, GuardTarget::Receiver).unwrap();
        assert_eq!(guard.matches, FormSet::from_arr(&[FT::REFR]));
        assert!(guard.excludes.is_empty());
    }
}
