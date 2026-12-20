use std::sync::Arc;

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
    Temp(FileId, ExprId, u8),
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
