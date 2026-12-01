use crate::lang::{
    builtin,
    declare::{Env, Expr},
};

#[derive(Clone, Copy)]
pub enum PreludeBinding {
    Namespace(&'static str),
    Exports,
}

#[derive(Clone, Copy)]
pub enum PreludeScope {
    Full,
    Only(&'static [BundledId]),
}

impl PreludeScope {
    const NONE: Self = Self::Only(&[]);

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
    pub install_intrinsics: Option<fn(&mut Env<'_>)>,
    pub prepare_body: Option<fn(&mut Expr<'_>)>,
    pub provides_io: bool,
}

impl BundledModule {
    const fn new(path: &'static str, text: &'static str) -> Self {
        Self {
            path,
            text,
            prelude_binding: None,
            prelude_scope: PreludeScope::Full,
            install_intrinsics: None,
            prepare_body: None,
            provides_io: false,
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

const CORE_PRELUDE: PreludeScope = PreludeScope::Only(&[BundledId::Io, BundledId::Ops]);

bundled_modules! {
    Root: "mod.eel";
    Io: "io.eel" {
        prelude_binding: Some(PreludeBinding::Namespace("io")),
        prelude_scope: PreludeScope::NONE,
        provides_io: true,
    };
    Ops: "ops.eel" {
        prelude_binding: Some(PreludeBinding::Exports),
        prelude_scope: PreludeScope::NONE,
        prepare_body: Some(builtin::mark_operator_forwarders),
    };
    Opt: "opt.eel" { prelude_scope: CORE_PRELUDE };
    Res: "res.eel";
    Str: "str.eel" {
        prelude_binding: Some(PreludeBinding::Namespace("str")),
        prelude_scope: CORE_PRELUDE,
        install_intrinsics: Some(builtin::str::install),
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
