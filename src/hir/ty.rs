use std::collections::HashMap;

use itertools::{EitherOrBoth, Itertools};

use super::{FileId, NameId, VarDeclType};
use crate::game_data::{Form, GlobalsDatabaseId};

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

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum Type {
    Any,
    Never,
    Class(ClassType),
    Function(Box<FunctionSignature>),
    Union(Vec<Type>),
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct ClassType {
    pub name: &'static str,
    pub type_args: Vec<Type>,
    pub variances: Vec<Variance>,
    pub fields: Vec<(String, Type)>,
    pub superclasses: Vec<&'static str>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum Variance {
    Covariant,
    Contravariant,
    Invariant,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct FunctionSignature {
    pub ret: Type,
    pub params: Vec<Type>,
}

pub mod classes {
    pub const VOID: &str = "void";
    pub const BOOL: &str = "bool";
    pub const NUMBER: &str = "number";
    pub const STRING: &str = "string";
    pub const REF: &str = "ref";
    pub const MAP: &str = "map";
    pub const RECORD: &str = "record";
    pub const FORM: &str = "Form";
}

impl Type {
    pub fn void() -> Self {
        Self::Class(ClassType::simple(classes::VOID))
    }

    pub fn bool_() -> Self {
        Self::Class(ClassType::with_superclass(classes::BOOL, classes::NUMBER))
    }

    pub fn number() -> Self {
        Self::Class(ClassType::simple(classes::NUMBER))
    }

    pub fn string() -> Self {
        Self::Class(ClassType::simple(classes::STRING))
    }

    pub fn ref_() -> Self {
        Self::Class(ClassType::simple(classes::REF))
    }

    pub fn form(form: Form) -> Self {
        let name = form.class_name();
        if name == classes::FORM {
            Self::Class(ClassType::simple(name))
        } else {
            Self::Class(ClassType::with_superclass(name, classes::FORM))
        }
    }

    pub fn map(key: Type, val: Type) -> Self {
        Self::Class(ClassType {
            name: classes::MAP,
            type_args: vec![key, val],
            variances: vec![Variance::Invariant, Variance::Covariant],
            fields: vec![],
            superclasses: vec![],
        })
    }

    pub fn record(fields: Vec<(String, Type)>) -> Self {
        Self::Class(ClassType {
            name: classes::RECORD,
            type_args: vec![],
            variances: vec![],
            fields,
            superclasses: vec![],
        })
    }

    pub fn as_map(&self) -> Option<(&Type, &Type)> {
        match self {
            Self::Class(c) if c.name == classes::MAP && c.type_args.len() == 2 => {
                Some((&c.type_args[0], &c.type_args[1]))
            }
            _ => None,
        }
    }

    pub fn as_class(&self) -> Option<&ClassType> {
        match self {
            Self::Class(c) => Some(c),
            _ => None,
        }
    }

    pub fn is_class(&self, name: &str) -> bool {
        matches!(self, Self::Class(c) if c.name == name)
    }
}

impl ClassType {
    pub fn simple(name: &'static str) -> Self {
        Self { name, type_args: vec![], variances: vec![], fields: vec![], superclasses: vec![] }
    }

    pub fn with_superclass(name: &'static str, superclass: &'static str) -> Self {
        Self {
            name,
            type_args: vec![],
            variances: vec![],
            fields: vec![],
            superclasses: vec![superclass],
        }
    }

    pub fn field(&self, key: &str) -> Option<&Type> {
        self.fields.iter().find(|(k, _)| k == key).map(|(_, v)| v)
    }

    pub fn is_form(&self) -> bool {
        self.name == classes::FORM || self.superclasses.contains(&classes::FORM)
    }

    fn variance_at(&self, index: usize) -> Variance {
        self.variances.get(index).copied().unwrap_or(Variance::Invariant)
    }
}

impl From<VarDeclType> for Type {
    fn from(value: VarDeclType) -> Self {
        match value {
            VarDeclType::Int | VarDeclType::Double | VarDeclType::Float => Type::number(),
            VarDeclType::Ref => Type::ref_(),
            VarDeclType::String => Type::string(),
            VarDeclType::Array => Type::map(Type::Any, Type::Any),
            VarDeclType::Unknown => Type::Any,
        }
    }
}

impl Type {
    pub fn is_subtype(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Never, _) => true,
            (Self::Any, _) | (_, Self::Any) => true,
            (Self::Class(a), Self::Class(b)) => a.is_subclass_of(b),
            (Self::Function(a), Self::Function(b)) => {
                a.ret.is_subtype(&b.ret)
                    && a.params.iter().zip(b.params.iter()).all(|(a, b)| b.is_subtype(a))
            }
            (Self::Union(a), b) => a.iter().all(|x| x.is_subtype(b)),
            (a, Self::Union(b)) => b.iter().any(|b| a.is_subtype(b)),
            (a, b) => a == b,
        }
    }
}

impl ClassType {
    pub fn is_subclass_of(&self, other: &ClassType) -> bool {
        if self.name == other.name {
            if self.name == classes::RECORD {
                return self
                    .fields
                    .iter()
                    .all(|(k, v)| other.field(k).is_some_and(|ov| v.is_subtype(ov)));
            }
            return self.type_args.iter().zip(other.type_args.iter()).enumerate().all(
                |(i, (a, b))| match self.variance_at(i) {
                    Variance::Covariant => a.is_subtype(b),
                    Variance::Contravariant => b.is_subtype(a),
                    Variance::Invariant => a.is_subtype(b) && b.is_subtype(a),
                },
            );
        }
        if self.superclasses.contains(&other.name) {
            return true;
        }
        matches!((self.name, other.name), ("ref", "number") | ("number", "ref"))
    }
}

impl Type {
    pub fn union(&self, other: &Self) -> Self {
        match (self, other) {
            (Self::Never, x) | (x, Self::Never) => x.clone(),
            (_, Self::Any) | (Self::Any, _) => Self::Any,
            (Self::Class(a), Self::Class(b)) if a.name == b.name => Self::Class(a.union_class(b)),
            (Self::Class(a), Self::Class(b)) => {
                if a.is_subclass_of(b) {
                    other.clone()
                } else if b.is_subclass_of(a) {
                    self.clone()
                } else {
                    Self::Union(vec![self.clone(), other.clone()])
                }
            }
            (Self::Function(a), Self::Function(b)) => Self::Function(Box::new(FunctionSignature {
                ret: a.ret.union(&b.ret),
                params: a
                    .params
                    .iter()
                    .zip_longest(b.params.iter())
                    .map(|x| match x {
                        EitherOrBoth::Both(a, b) => a.union(b),
                        EitherOrBoth::Left(x) | EitherOrBoth::Right(x) => x.union(&Self::void()),
                    })
                    .collect(),
            })),
            (a @ Self::Union(_), Self::Union(b)) => b.iter().fold(a.clone(), |acc, x| acc.union(x)),
            (Self::Union(a), b) | (b, Self::Union(a)) => {
                let mut arr = a.clone();
                if !arr.iter().any(|x| b.is_subtype(x)) {
                    arr.push(b.clone());
                }
                Self::Union(arr)
            }
            (a, b) if a == b => a.clone(),
            (a, b) => Self::Union(vec![a.clone(), b.clone()]),
        }
    }
}

impl ClassType {
    pub fn union_class(&self, other: &ClassType) -> ClassType {
        let type_args =
            self.type_args.iter().zip(other.type_args.iter()).map(|(a, b)| a.union(b)).collect();
        let mut fields = self.fields.clone();
        for (k, v) in &other.fields {
            if let Some(field) = fields.iter_mut().find(|(fk, _)| fk == k) {
                field.1 = field.1.union(v);
            } else {
                fields.push((k.clone(), v.clone()));
            }
        }
        ClassType {
            name: self.name,
            type_args,
            variances: self.variances.clone(),
            fields,
            superclasses: self.superclasses.clone(),
        }
    }
}

impl Type {
    pub fn to_string(&self, indent: usize) -> String {
        match self {
            Self::Any => "any".into(),
            Self::Never => "never".into(),
            Self::Class(c) => c.display(indent),
            Self::Function(x) => {
                if x.ret == Self::void() {
                    format!("fn({})", x.params.iter().map(|x| x.to_string(indent)).join(", "))
                } else {
                    format!(
                        "fn({}) -> {}",
                        x.params.iter().map(|x| x.to_string(indent)).join(", "),
                        x.ret.to_string(indent)
                    )
                }
            }
            Self::Union(x) => {
                if x.len() == 2
                    && x.contains(&Type::void())
                    && let Some(other) = x.iter().find(|x| *x != &Type::void())
                {
                    format!("{}?", other.to_string(indent))
                } else {
                    x.iter().map(|x| x.to_string(indent)).join(" | ")
                }
            }
        }
    }

    pub fn to_string_with_name(&self, name: &str, indent: usize) -> String {
        match self {
            Self::Function(x) => {
                if x.ret == Self::void() {
                    format!(
                        "fn {name}({})",
                        x.params.iter().map(|x| x.to_string(indent)).join(", ")
                    )
                } else {
                    format!(
                        "fn {name}({}) -> {}",
                        x.params.iter().map(|x| x.to_string(indent)).join(", "),
                        x.ret.to_string(indent)
                    )
                }
            }
            x => format!("{} {name}", x.to_string(indent)),
        }
    }
}

impl ClassType {
    pub fn display(&self, indent: usize) -> String {
        match self.name {
            classes::MAP => {
                let key =
                    self.type_args.first().map(|t| t.to_string(indent)).unwrap_or("any".into());
                let val =
                    self.type_args.get(1).map(|t| t.to_string(indent)).unwrap_or("any".into());
                if key == "number" { format!("array<{val}>") } else { format!("map<{key}, {val}>") }
            }
            classes::RECORD => {
                if self.fields.is_empty() {
                    "{}".into()
                } else {
                    let indent_str = format!("\n{}", "    ".repeat(indent + 1));
                    format!(
                        "{{{indent_str}{}\n{}}}",
                        self.fields
                            .iter()
                            .map(|(k, v)| format!("{k}: {}", v.to_string(indent + 1)))
                            .join(&indent_str),
                        "    ".repeat(indent),
                    )
                }
            }
            name => name.to_string(),
        }
    }
}
