use crate::lang::{
    builtin,
    declare::{Env, Expr},
};

#[derive(Clone, Copy)]
pub enum PreludeBinding {
    Namespace(&'static str),
    Symbol(&'static str),
    Exports,
}

#[derive(Clone, Copy)]
pub enum PreludeScope {
    Full,
    Only(&'static [BundledId]),
}

impl PreludeScope {
    const NONE: Self = Self::Only(&[]);
    const CORE: Self = Self::Only(&[BundledId::Io, BundledId::Ops]);
    const CORE_WITH_TUPLE: Self = Self::Only(&[BundledId::Io, BundledId::Ops, BundledId::Tuple]);

    pub fn imports(self) -> impl Iterator<Item = (BundledId, PreludeBinding)> {
        let modules = match self {
            Self::Full => BundledId::ALL,
            Self::Only(modules) => modules,
        };

        modules
            .iter()
            .filter_map(|&id| id.module().prelude_binding.map(|binding| (id, binding)))
    }
}

pub struct BundledModule {
    pub path: &'static str,
    pub text: &'static str,
    prelude_binding: Option<PreludeBinding>,
    pub prelude_scope: PreludeScope,
    pub literal_constructor: Option<(&'static str, &'static str)>,
    pub install_intrinsics: Option<fn(&mut Env<'_>)>,
    pub prepare_body: Option<fn(&mut Expr<'_>)>,
}

impl BundledModule {
    const fn new(path: &'static str, text: &'static str) -> Self {
        Self {
            path,
            text,
            prelude_binding: None,
            prelude_scope: PreludeScope::Full,
            literal_constructor: None,
            install_intrinsics: None,
            prepare_body: None,
        }
    }
}

macro_rules! bundled_modules {
    ($($id:ident: $file:literal $({ $($field:ident: $value:expr),* $(,)? })?;)*) => {
        #[derive(Clone, Copy, PartialEq, Eq, Hash)]
        pub enum BundledId {
            $($id),*
        }

        impl BundledId {
            const ALL: &[Self] = &[$(Self::$id),*];

            pub fn module(self) -> &'static BundledModule {
                match self {
                    $(Self::$id => {
                        static MODULE: BundledModule = BundledModule {
                            $($($field: $value,)*)?
                            ..BundledModule::new(
                                concat!("std/", $file),
                                include_str!(concat!("../std/", $file)),
                            )
                        };
                        &MODULE
                    }),*
                }
            }
        }
    };
}

bundled_modules! {
    Root: "mod.eel";
    Array: "array.eel" {
        prelude_binding: Some(PreludeBinding::Namespace("array")),
        prelude_scope: PreludeScope::CORE_WITH_TUPLE,
        literal_constructor: Some((builtin::array::literal::CTOR, "Array")),
        install_intrinsics: Some(builtin::array::install),
    };
    Collections: "collections.eel" {
        install_intrinsics: Some(builtin::collections::install),
    };
    Fmt: "fmt.eel" {
        prelude_binding: Some(PreludeBinding::Symbol("$")),
        prelude_scope: PreludeScope::Only(&[
            BundledId::Io, BundledId::Ops, BundledId::Tuple, BundledId::Str,
        ]),
    };
    Fs: "fs.eel";
    Io: "io.eel" {
        prelude_binding: Some(PreludeBinding::Namespace("io")),
        prelude_scope: PreludeScope::NONE,
    };
    Iter: "iter.eel" {
        prelude_scope: PreludeScope::Only(&[
            BundledId::Io, BundledId::Ops, BundledId::Tuple, BundledId::Array,
        ]),
    };
    Ops: "ops.eel" {
        prelude_binding: Some(PreludeBinding::Exports),
        prelude_scope: PreludeScope::NONE,
        prepare_body: Some(builtin::mark_operator_forwarders),
    };
    Opt: "opt.eel" { prelude_scope: PreludeScope::CORE };
    Prim: "prim.eel" {
        prelude_scope: PreludeScope::NONE,
        install_intrinsics: Some(builtin::prim::install_intrinsics),
        prepare_body: Some(builtin::mark_primitive_method_bodies),
    };
    Res: "res.eel";
    Rng: "rng.eel";
    Str: "str.eel" {
        prelude_binding: Some(PreludeBinding::Namespace("str")),
        prelude_scope: PreludeScope::CORE_WITH_TUPLE,
        literal_constructor: Some((builtin::str::literal::CTOR, "Str")),
        install_intrinsics: Some(builtin::str::install),
    };
    Templates: "templates.eel" { prelude_scope: PreludeScope::NONE };
    Tuple: "tuple.eel" {
        prelude_binding: Some(PreludeBinding::Namespace("tuple")),
        prelude_scope: PreludeScope::CORE,
        literal_constructor: Some((builtin::tuple::literal::CTOR, "Tuple")),
        install_intrinsics: Some(builtin::tuple::install),
    };
}

impl BundledId {
    pub fn find(directory: &str, name: &str) -> Option<Self> {
        let file = format!("{directory}/{name}.eel");
        let index = format!("{directory}/{name}/mod.eel");
        Self::ALL.iter().copied().find(|id| {
            let path = id.module().path;
            path == file || path == index
        })
    }
}
