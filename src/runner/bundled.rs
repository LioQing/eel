use crate::lang::{
    builtin,
    declare::{Env, Expr},
};

#[derive(Clone, Copy)]
pub enum PreludeScope {
    Full,
    Operators,
    None,
}

pub struct BundledModule {
    pub path: &'static str,
    pub text: &'static str,
    pub prelude_scope: PreludeScope,
    literal_constructor: Option<(&'static str, &'static str)>,
    pub install_intrinsics: Option<fn(&mut Env<'_>)>,
    pub prepare_body: Option<fn(&mut Expr<'_>)>,
}

impl BundledModule {
    const fn new(path: &'static str, text: &'static str) -> Self {
        Self {
            path,
            text,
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
    Cmp: "cmp.eel" {
        prelude_scope: PreludeScope::None,
        prepare_body: Some(builtin::mark_comparison_forwarders),
    };
    Array: "array.eel" {
        prelude_scope: PreludeScope::Operators,
        literal_constructor: Some((builtin::array::literal::CTOR, "Array")),
        install_intrinsics: Some(builtin::array::install),
    };
    Collections: "collections.eel" {
        install_intrinsics: Some(builtin::collections::install),
    };
    Fmt: "fmt.eel" {
        prelude_scope: PreludeScope::Operators,
        install_intrinsics: Some(builtin::fmt::install),
    };
    Fs: "fs.eel";
    Io: "io.eel" {
        prelude_scope: PreludeScope::None,
    };
    Iter: "iter.eel" {
        prelude_scope: PreludeScope::Operators,
        install_intrinsics: Some(builtin::iter::install),
    };
    Ops: "ops.eel" {
        prelude_scope: PreludeScope::None,
        prepare_body: Some(builtin::mark_operator_forwarders),
    };
    Opt: "opt.eel" { prelude_scope: PreludeScope::Operators };
    Prim: "prim.eel" {
        prelude_scope: PreludeScope::None,
        install_intrinsics: Some(builtin::prim::install_intrinsics),
        prepare_body: Some(builtin::mark_primitive_method_bodies),
    };
    Res: "res.eel";
    Rng: "rng.eel";
    Str: "str.eel" {
        prelude_scope: PreludeScope::Operators,
        literal_constructor: Some((builtin::str::literal::CTOR, "Str")),
        install_intrinsics: Some(builtin::str::install),
    };
    Templates: "templates.eel" { prelude_scope: PreludeScope::None };
    Tuple: "tuple.eel" {
        prelude_scope: PreludeScope::Operators,
        literal_constructor: Some((builtin::tuple::literal::CTOR, "Tuple")),
        install_intrinsics: Some(builtin::tuple::install),
    };
}

impl BundledId {
    pub fn literal_constructors() -> impl Iterator<Item = (Self, (&'static str, &'static str))> {
        Self::ALL
            .iter()
            .copied()
            .filter_map(|id| id.module().literal_constructor.map(|ctor| (id, ctor)))
    }

    pub fn find(directory: &str, name: &str) -> Option<Self> {
        let file = format!("{directory}/{name}.eel");
        let index = format!("{directory}/{name}/mod.eel");
        Self::ALL.iter().copied().find(|id| {
            let path = id.module().path;
            path == file || path == index
        })
    }
}
