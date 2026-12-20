use std::{iter::Peekable, str::Chars, sync::Arc};

use strum::VariantArray;

use super::ty::{ArrayKinds, FunctionSignature, Param, ParamOwner, Ty, TyParam};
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

/// A declared function.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct FnDecl {
    pub name: String,
    /// The signature as it is declared. Its types are written with its type
    /// parameters, and a call has its own type for each of them.
    pub sig: FunctionSignature,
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
/// `callee` as a return type means whatever the function passed in returns.
///
/// `array<T>` is a packed array, `map<number, T>` and `map<string, T>` are the
/// two kinds of map, and `arrayvar<T>` is any of them. In `map<K, V>`, a type
/// parameter `K` also makes it any of them, and keeps the kind for the return.
///
/// The type parameters of a signature are in angle brackets after its name,
/// each with the bound of what it can be, if it has one: `Foo<T:
/// number|string>`.
///
/// A parameter that a call can leave out has a `?` after its type, and the
/// last one takes every argument that is left with `...` after it. `0..19` is
/// each whole number from 0 to 19.
///
/// A type that depends on what a type parameter is at a call is a `match` on
/// the parameter, see [`MatchTy`](super::ty::MatchTy): `match T { "a" =>
/// number, _ => string }`. Its arms are tried in order, and `_` takes what
/// the ones before it left. A function has one signature, so that this is
/// what says that it returns one type for some arguments and another for
/// others.
const OVERRIDES: &[&str] = &[
    "Call(ref, any...) -> callee",
    "CallAfterFrames(number, ref, number?, any...) -> number",
    "CallAfterSeconds(number, ref, number?, any...) -> number",
    "CallForSeconds(number, ref, number?, any...) -> number",
    // Anything that isn't a map makes a packed array.
    r#"ar_Construct<K: string>(K) -> match K {
        "array" => array<any>,
        "map" => map<number, any>,
        "stringmap" => map<string, any>,
        _ => array<any>,
    }"#,
    // The first key decides the kind, and later keys of another type are ignored.
    "ar_Map<K: number|bool|string, V>(pair<K, V>, pair<any, V>...) -> match K {
        number|bool => map<number, V>,
        string => map<string, V>,
    }",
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
    r#"TypeOf<T>(T) -> match T {
        number|bool => "Number",
        string => "String",
        ref => "Form",
        array<any> => "Array"|"<Bad Array>",
        map<number, any> => "Map"|"<Bad Array>",
        map<string, any> => "StringMap"|"<Bad Array>",
        _ => "NULL",
    }"#,
    // Weapons only match the weapon slot, but armor can take it too, as Dead
    // Money's nvdlc01starletSkeleton does.
    "GetEquippedObject<S: 0..19>(S) -> match S {
        5 => WEAP|ARMO,
        _ => ARMO,
    }",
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

    /// The function as a value, which returns what a command does of what
    /// it is declared to return, see [`returned`].
    pub fn ty(&self) -> Ty {
        Ty::func(FunctionSignature { ret: returned(self.sig.ret.clone()), ..self.sig.clone() })
    }

    /// The signature of the function under a name.
    pub fn signature(&self, name: &str) -> String {
        self.ty().to_string_with_name(name)
    }
}

/// What a command returns of a type that it is declared to return. It might
/// be nothing where it is a form or an array: a command that has none to
/// return returns 0, which is no form and no array. The declarations don't
/// say which commands always have one, so that every one might have none.
///
/// A string that is returned is one, and a number in place of nothing is 0.
///
/// A type that goes by a type parameter is that in each of its arms.
pub fn returned(ty: Ty) -> Ty {
    let numeric = Ty::number().union(&Ty::bool_());
    let ty = ty.map_arms(&|x| returned(x.clone()));
    let is_held = !ty.is_any() && (!ty.form_set().is_empty() || ty.as_array().is_some());
    if is_held && !ty.overlaps(&numeric) { ty.union(&Ty::none()) } else { ty }
}

/// The override table, with one entry per function.
pub fn overrides() -> Vec<FnDecl> {
    parse_signatures(OVERRIDES)
}

/// The functions of a list of signatures, each of which is of another
/// function.
pub fn parse_signatures(signatures: &[&str]) -> Vec<FnDecl> {
    let mut decls: Vec<FnDecl> = vec![];
    for signature in signatures {
        let decl = parse_signature(signature)
            .unwrap_or_else(|| panic!("invalid override signature: {signature}"));
        assert!(decls.iter().all(|x| x.name != decl.name), "{} has two signatures", decl.name);
        decls.push(decl);
    }
    decls
}

/// The return type of an override that returns what its callee returns, which
/// is `any` until a call knows the callee.
const CALLEE_RET: &str = "callee";

fn parse_signature(text: &str) -> Option<FnDecl> {
    let mut p = SignatureParser { chars: text.chars().peekable(), generics: vec![] };
    let name = p.ident();

    if p.eat('<') {
        loop {
            let param = p.ident();
            let bound = if p.eat(':') { p.ty()? } else { Ty::Any };
            let owner = ParamOwner::Command(name.as_str().into());
            p.generics.push(TyParam { owner, name: param.into(), bound });
            if !p.eat(',') {
                break;
            }
        }
        p.expect('>')?;
    }

    p.expect('(')?;
    let (params, rest) = p.params()?;
    let ret = if p.eat('-') {
        p.expect('>')?;
        p.ty()?
    } else {
        Ty::void()
    };

    Some(FnDecl {
        name,
        sig: FunctionSignature { generics: p.generics, params, rest, ret },
        source: DeclSource::Override,
        receiver: None,
        callee: None,
        guard: None,
    })
}

struct SignatureParser<'a> {
    chars: Peekable<Chars<'a>>,
    /// The type parameters of the signature, which its types can name.
    generics: Vec<TyParam>,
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

    fn ty(&mut self) -> Option<Ty> {
        let mut ty = self.ty_part()?;
        while self.eat('|') {
            ty = ty.union(&self.ty_part()?);
        }
        Some(ty)
    }

    fn ty_part(&mut self) -> Option<Ty> {
        if self.eat('"') {
            let mut text = String::new();
            while let Some(c) = self.chars.next_if(|x| *x != '"') {
                text.push(c);
            }
            self.expect('"')?;
            return Some(Ty::string_lit(&text));
        }

        let name = self.ident();
        if let Some(param) = self.generic(&name) {
            return Some(Ty::param(param));
        }
        match name.as_str() {
            "match" => {
                let on = self.ident();
                let on = self.generic(&on)?;
                self.expect('{')?;
                let mut arms = vec![];
                while !self.eat('}') {
                    let pat = self.pat()?;
                    self.expect('=')?;
                    self.expect('>')?;
                    arms.push((pat, self.ty()?));
                    self.eat(',');
                }
                Some(Ty::matching(on, arms))
            }
            "fn" => {
                self.expect('(')?;
                let (params, rest) = self.params()?;
                self.expect('-')?;
                self.expect('>')?;
                let ret = self.ty()?;
                Some(Ty::func(FunctionSignature { generics: vec![], params, rest, ret }))
            }
            "array" if self.eat('<') => Some(Ty::arrays(ArrayKinds::ARRAY, self.ty_end()?)),
            "arrayvar" => {
                self.expect('<')?;
                Some(Ty::arrays(ArrayKinds::ALL, self.ty_end()?))
            }
            "map" => {
                self.expect('<')?;
                let key = self.ty()?;
                self.expect(',')?;
                let value = self.ty_end()?;
                match key.as_param() {
                    Some(param) => Some(Ty::keyed(param.clone(), value)),
                    None if key.has_params() => None,
                    None => Some(Ty::arrays(ArrayKinds::for_key(&key) - ArrayKinds::ARRAY, value)),
                }
            }
            "pair" => {
                self.expect('<')?;
                let key = self.ty()?;
                self.expect(',')?;
                Some(Ty::pair(key, self.ty_end()?))
            }
            name if self.is_range() => {
                // The `..` between the two numbers.
                self.chars.nth(1);
                let range = name.parse::<u8>().ok()?..=self.ident().parse::<u8>().ok()?;
                range.map(|x| Ty::number_lit(f64::from(x))).reduce(|acc, x| acc.union(&x))
            }
            name => named_ty(name),
        }
    }

    /// The parameters of a signature after its `(`: the ones that take an
    /// argument each, and the one that takes the rest. Nothing comes after
    /// that one.
    fn params(&mut self) -> Option<(Vec<Param>, Option<Ty>)> {
        let mut params = vec![];
        while !self.eat(')') {
            let ty = self.ty()?;
            let optional = self.eat('?');
            if self.eat('.') {
                self.expect('.')?;
                self.expect('.')?;
                self.expect(')')?;
                return Some((params, Some(ty)));
            }
            params.push(Param { ty, optional });
            self.eat(',');
        }
        Some((params, None))
    }

    /// Whether what follows is the `..` of a range and the number that it
    /// ends with, as after the `0` of `0..19`. Three dots are of a parameter
    /// that takes the rest, and no range.
    fn is_range(&self) -> bool {
        let mut rest = self.chars.clone();
        rest.next() == Some('.')
            && rest.next() == Some('.')
            && rest.next().is_some_and(|x| x.is_ascii_digit())
    }

    fn generic(&self, name: &str) -> Option<TyParam> {
        self.generics.iter().find(|x| *x.name == *name).cloned()
    }

    /// The pattern of an arm of a `match`: a type, or `_` for whatever is
    /// left.
    fn pat(&mut self) -> Option<Ty> {
        self.skip_spaces();
        let mut rest = self.chars.clone();
        let is_rest = rest.next() == Some('_') && rest.next().is_none_or(|x| !x.is_alphanumeric());
        if is_rest {
            self.chars.next();
            return Some(Ty::Any);
        }
        self.ty()
    }

    /// A type that closes a list of type arguments.
    fn ty_end(&mut self) -> Option<Ty> {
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
        let sig = &decl.sig;
        let [param] = sig.generics.as_slice() else { panic!("{:?}", sig.generics) };
        assert_eq!(*param, TyParam {
            owner: ParamOwner::Command("ar_Append".into()),
            name: "T".into(),
            bound: Ty::Any,
        });
        assert_eq!(sig.params[1].ty, Ty::param(param.clone()));
        assert_eq!(sig.params[0].ty, Ty::array(Ty::param(param.clone())));
        assert_eq!(sig.ret, Ty::number());
    }

    #[test]
    fn a_type_parameter_has_the_bound_that_it_is_declared_with() {
        let decl = parse_signature("Foo<T: number|string, U>(T, U) -> T").unwrap();
        let generics = &decl.sig.generics;
        assert_eq!(generics[0].bound, Ty::number().union(&Ty::string()));
        assert_eq!(generics[1].bound, Ty::Any);
        // No call says what the parameter is in the function as a value,
        // which leaves its bound.
        assert_eq!(decl.sig.params[0].ty.erased(), Ty::number().union(&Ty::string()));
        assert_eq!(decl.ty().to_string(), "fn<T: number | string, U>(T, U) -> T");
    }

    #[test]
    fn a_type_parameter_is_one_of_a_union() {
        let decl = parse_signature("Foo<T>(T|string) -> array<T|number>").unwrap();
        let sig = &decl.sig;
        let t = Ty::param(sig.generics[0].clone());
        assert_eq!(sig.params[0].ty, t.union(&Ty::string()));
        assert_eq!(sig.ret, Ty::array(t.union(&Ty::number())));
    }

    #[test]
    fn the_key_of_a_map_is_a_type_parameter_or_a_type() {
        let decl = parse_signature("Foo<K, V>(map<K, V>) -> array<K>").unwrap();
        let sig = &decl.sig;
        let (k, v) = (sig.generics[0].clone(), sig.generics[1].clone());
        assert_eq!(sig.params[0].ty, Ty::keyed(k, Ty::param(v)));
        assert_eq!(sig.params[0].ty.to_string(), "map<K, V>");
        assert!(parse_signature("Foo<K>(map<K|number, any>)").is_none());
    }

    #[test]
    fn a_type_that_goes_by_a_type_parameter_parses() {
        let text =
            r#"Foo<K: string>(K) -> match K { "a" => number, "b" | "c" => string, _ => ref }"#;
        let decl = parse_signature(text).unwrap();
        let k = decl.sig.generics[0].clone();
        let arms = vec![
            (Ty::string_lit("a"), Ty::number()),
            (Ty::string_lit("b").union(&Ty::string_lit("c")), Ty::string()),
            (Ty::Any, Ty::ref_()),
        ];
        assert_eq!(decl.sig.ret, Ty::matching(k, arms));
        assert_eq!(
            decl.ty().to_string(),
            r#"fn<K: string>(K) -> match K { "a" => number, "b" | "c" => string, _ => ref? }"#
        );
        // Only a type parameter of the signature can be matched on.
        assert!(parse_signature("Foo(number) -> match K { 1 => number }").is_none());
    }

    #[test]
    fn what_a_command_returns_might_be_nothing_in_each_arm() {
        let decl = parse_signature("Foo<T>(T) -> match T { number => ref, _ => number }").unwrap();
        let t = decl.sig.generics[0].clone();
        let arms = vec![(Ty::number(), Ty::ref_().or_nothing()), (Ty::Any, Ty::number())];
        assert_eq!(decl.ty().as_func().unwrap().ret, Ty::matching(t, arms));
    }

    #[test]
    #[should_panic(expected = "Foo has two signatures")]
    fn a_function_has_one_signature() {
        parse_signatures(&["Foo(number)", "Foo(string)"]);
    }

    fn param(signature: &str) -> Ty {
        parse_signature(signature).unwrap().sig.params[0].ty.erased()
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
        let sig = parse_signature("Foo(ref, number?, any...)").unwrap().sig;
        assert_eq!(sig.params, [Param::required(Ty::ref_()), Param {
            ty: Ty::number(),
            optional: true
        }]);
        assert_eq!(sig.rest, Some(Ty::Any));
        assert_eq!(parse_signature("Foo(ref)").unwrap().sig.rest, None);
        // Nothing comes after the parameter that takes the rest.
        assert!(parse_signature("Foo(any..., number)").is_none());

        let callback = param("Foo(fn(number?, string...) -> bool)");
        let sig = callback.as_func().unwrap();
        assert_eq!(sig.params, [Param { ty: Ty::number(), optional: true }]);
        assert_eq!(sig.rest, Some(Ty::string()));
    }

    #[test]
    fn a_range_is_each_whole_number_of_it() {
        let slots = Ty::number_lit(2.0).union(&Ty::number_lit(3.0)).union(&Ty::number_lit(4.0));
        assert_eq!(param("Foo(2..4)"), slots);
        assert_eq!(param("Foo(2..4|\"a\")"), slots.union(&Ty::string_lit("a")));
        assert_eq!(parse_signature("Foo(2..4...)").unwrap().sig.rest, Some(slots));
        // One number takes the rest like any type does.
        assert_eq!(parse_signature("Foo(5...)").unwrap().sig.rest, Some(Ty::number_lit(5.0)));
        assert!(parse_signature("Foo(4..2)").is_none());
        // A range that ends with no number that it can end with is none,
        // and not its first number.
        assert!(parse_signature("Foo(0..300)").is_none());
        assert!(parse_signature("Foo(0..19x)").is_none());
        assert!(parse_signature("Foo(300..305)").is_none());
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
