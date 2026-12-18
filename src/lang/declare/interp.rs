use super::*;
use std::{
    cell::{Cell, OnceCell, RefCell},
    collections::{HashMap, HashSet},
    rc::Weak,
};

pub type EvalStack = reblessive::Stack;
pub type EvalFrame = reblessive::Stk;

pub type Env<'src> = rpds::HashTrieMap<&'src str, ValueRef<'src>>;

pub type FieldScope<'src> = (Env<'src>, HashSet<&'src str>);

// Each plan contains just the earlier methods needed by the requested method,
// in lexical order. Never store a receiver in its constructor's table.
pub type Method<'src> = (&'src str, Rc<FnExpr<'src, Rc<Spanned<Expr<'src>>>>>);
pub type MethodTable<'src> = HashMap<&'src str, Vec<Method<'src>>>;

#[derive(Debug)]
pub struct SelfAlias<'src> {
    pub name: &'src str,
    // The running evaluator owns the scope. Its values may capture this alias.
    initializing: RefCell<Weak<RefCell<FieldScope<'src>>>>,
}

impl<'src> SelfAlias<'src> {
    pub fn new(name: &'src str) -> Self {
        Self {
            name,
            initializing: RefCell::default(),
        }
    }

    pub fn begin_fields(&self, scope: FieldScope<'src>) -> Rc<RefCell<FieldScope<'src>>> {
        let scope = Rc::new(RefCell::new(scope));
        *self.initializing.borrow_mut() = Rc::downgrade(&scope);
        scope
    }

    pub fn active_fields(&self) -> Option<Rc<RefCell<FieldScope<'src>>>> {
        self.initializing.borrow().upgrade()
    }
}

impl PartialEq for SelfAlias<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.name == other.name
    }
}

#[derive(Debug)]
pub struct ModuleDef<'src> {
    pub group: Weak<RecursionGroup<'src>>,
    pub path: String,
    pub definition_span: Span,
    pub exports: HashMap<&'src str, Option<Fixity>>,
    pub structure: OnceCell<Struct<'src>>,
    pub bindings: OnceCell<Env<'src>>,
    pub initializing: Cell<bool>,
}

/// The loader owns the definitions. Captured imports must not keep a cycle alive.
#[derive(Debug, Clone)]
pub enum ModuleRef<'src> {
    Imported(Weak<ModuleDef<'src>>),
    Inline(Rc<ModuleDef<'src>>),
    Recursive(Rc<RecursionGroup<'src>>, &'src str),
}

impl PartialEq for ModuleRef<'_> {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Imported(a), Self::Imported(b)) => a.ptr_eq(b),
            (Self::Inline(a), Self::Inline(b)) => Rc::ptr_eq(a, b),
            (Self::Recursive(a, x), Self::Recursive(b, y)) => Rc::ptr_eq(a, b) && x == y,
            _ => false,
        }
    }
}

impl<'src> ModuleRef<'src> {
    pub fn definition(&self) -> Rc<ModuleDef<'src>> {
        match self {
            Self::Imported(module) => module.upgrade().expect("module loader outlives evaluation"),
            Self::Inline(module) => Rc::clone(module),
            Self::Recursive(group, name) => group.modules[name].definition(),
        }
    }
}

impl<'src> ModuleDef<'src> {
    pub fn diagnostic(&self, span: Span, message: impl Into<String>) -> Diagnostic {
        Diagnostic::new(span, message).with_related(self.definition_span, "Module defined here")
    }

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
    pub value: ValueRef<'src>,
}

pub type Bindings<'src> = Vec<Binding<'src>>;

#[derive(Debug, Clone, PartialEq)]
pub struct StructArg<'src> {
    pub name: Option<&'src str>,
    pub value: ValueRef<'src>,
}

pub type StructArgs<'src> = Rc<[StructArg<'src>]>;
