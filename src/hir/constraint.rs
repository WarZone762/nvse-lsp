use std::{iter, sync::Arc};

use super::{
    ExprId, FileId, NameId,
    ty::{Caseless, Ty},
};
use crate::hir::decl::DeclSource;

pub const MAX_TV_DEPTH: usize = 4;

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct TyVar {
    pub root: TvRoot,
    pub path: Vec<TvProj>,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TvRoot {
    Local(FileId, NameId),
    Global(Arc<str>),
    Lambda(FileId, ExprId),
    /// What an expression has a type variable for besides the ones of its
    /// names.
    Temp(FileId, ExprId, Temp),
}

/// What a temporary type variable of an expression is of.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Temp {
    /// What the expression makes: an array, a pair, or one value of two.
    Value,
    /// A type parameter of a signature that a call instantiates, by its
    /// index in the signature.
    Generic(CallSig, u8),
    /// What a call returns by a signature.
    Ret(CallSig),
    /// The function that the expression names, as it is there: see
    /// [`Constraint::Inst`].
    Instance,
}

/// A signature that a call instantiates. A command that calls a function has
/// two at one call.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum CallSig {
    /// The one of the command that is called.
    Command,
    /// The one of the function that is called as a value: by a call of its
    /// own, or by a command that calls it.
    Function,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum TvProj {
    Elem,
    Field(Caseless),
    Param(u8),
    Ret,
}

impl TyVar {
    pub fn new(root: TvRoot) -> Self {
        Self { root, path: vec![] }
    }

    pub fn global(name: &str) -> Self {
        Self::new(TvRoot::Global(name.to_ascii_lowercase().into()))
    }

    pub fn project(&self, proj: TvProj) -> Option<Self> {
        if self.path.len() >= MAX_TV_DEPTH {
            return None;
        }

        let mut path = self.path.clone();
        path.push(proj);

        Some(Self { root: self.root.clone(), path })
    }

    pub fn elem(&self) -> Option<Self> {
        self.project(TvProj::Elem)
    }

    pub fn field(&self, name: &str) -> Option<Self> {
        self.project(TvProj::Field(name.into()))
    }

    pub fn param(&self, index: usize) -> Option<Self> {
        self.project(TvProj::Param(u8::try_from(index).ok()?))
    }

    pub fn ret(&self) -> Option<Self> {
        self.project(TvProj::Ret)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum Constraint {
    Lower(Ty, TyVar),
    Sub(TyVar, TyVar),
    Upper(TyVar, Ty),
    /// What the first holds is stored in the second, which is a `ref`
    /// variable. That is [`Constraint::Sub`] for all but a number, which is
    /// the ID of a form there (see [`Ty::stored_in_ref`]): the variable
    /// holds the form, and what the number comes from holds no form for it.
    StoredInRef(TyVar, TyVar),
    /// The second is the first as one place has it that names it: a
    /// function, with parameters and a return of that place alone. What is
    /// passed to the function there gets into it, and comes out of it at no
    /// other place. A call by the name is such a place, and so is one that
    /// passes the function on: whatever calls it from there calls the
    /// function of that place.
    ///
    /// That holds for a name that is one function for good. A variable can
    /// hold a function that its own function was called with, and what such
    /// a function is passed is no more of this call than of that one: a call
    /// of a variable is [`Constraint::Sub`] of its parts.
    Inst(TyVar, TyVar),
    /// A variable that each call of its function has one of: it is declared
    /// in a function, and nothing else names it. What is stored in it at one
    /// call is not there at another. Any other variable holds what was
    /// stored in it whichever call reads it.
    Private(TvRoot),
}

impl Constraint {
    /// The roots of the type variables that the constraint names. They are
    /// all that it is between: what it says of a type variable gets to the
    /// parts of that one, and to no other root.
    pub fn roots(&self) -> impl Iterator<Item = &TvRoot> {
        let (first, second) = match self {
            Self::Lower(_, tv) | Self::Upper(tv, _) => (&tv.root, None),
            Self::Sub(from, to) | Self::StoredInRef(from, to) | Self::Inst(from, to) => {
                (&from.root, Some(&to.root))
            }
            Self::Private(root) => (root, None),
        };
        iter::once(first).chain(second)
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ExprTy {
    pub ty: Ty,
    pub tv: Option<TyVar>,
    pub source: DeclSource,
}

impl ExprTy {
    pub fn new(ty: Ty, tv: Option<TyVar>) -> Self {
        Self { ty, tv, source: DeclSource::User }
    }

    pub fn any() -> Self {
        Self::from(Ty::Any)
    }

    pub fn with_source(self, source: DeclSource) -> Self {
        Self { source, ..self }
    }
}

impl From<Ty> for ExprTy {
    fn from(ty: Ty) -> Self {
        Self::new(ty, None)
    }
}
