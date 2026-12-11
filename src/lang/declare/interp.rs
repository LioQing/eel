use super::*;
use std::{
    cell::{Cell, OnceCell},
    collections::HashMap,
    rc::Weak,
};

pub type EvalStack = reblessive::Stack;
pub type EvalFrame = reblessive::Stk;

pub type Env<'src> = rpds::HashTrieMap<&'src str, Rc<Value<'src>>>;

#[derive(Debug)]
pub struct ModuleDef<'src> {
    pub path: String,
    pub exports: HashMap<&'src str, Option<Fixity>>,
    pub structure: OnceCell<Struct<'src>>,
    pub bindings: OnceCell<Env<'src>>,
    pub initializing: Cell<bool>,
}

/// The loader owns the definitions. Captured imports must not keep a cycle alive.
#[derive(Debug, Clone)]
pub struct ModuleRef<'src>(pub Weak<ModuleDef<'src>>);

impl PartialEq for ModuleRef<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.0.ptr_eq(&other.0)
    }
}

impl<'src> ModuleRef<'src> {
    pub fn definition(&self) -> Rc<ModuleDef<'src>> {
        self.0.upgrade().expect("module loader outlives evaluation")
    }
}

impl<'src> ModuleDef<'src> {
    pub fn structure(&self) -> &Struct<'src> {
        self.structure
            .get()
            .expect("module linked before evaluation")
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct ImportedSymbol<'src> {
    pub module: ModuleRef<'src>,
    pub name: Spanned<&'src str>,
}

#[derive(Debug, Clone, PartialEq)]
pub struct Binding<'src> {
    pub name: &'src str,
    pub value: Rc<Value<'src>>,
}

pub type Bindings<'src> = Vec<Binding<'src>>;

#[derive(Debug, Clone, PartialEq)]
pub struct StructArg<'src> {
    pub name: Option<&'src str>,
    pub value: Rc<Value<'src>>,
}

pub type StructArgs<'src> = Rc<[StructArg<'src>]>;
