use std::{
    collections::HashMap,
    fs, io,
    path::{Path, PathBuf},
    rc::Rc,
};

use chumsky::prelude::*;

use crate::{
    RunOptions,
    lang::{builtin, declare::*, diagnostic::Diagnostic, fixity, parse},
};

use super::{
    io_action::IoConstructors,
    source::{Source, SourceMap, SourceOrigin},
};

#[derive(Clone, Copy)]
struct BundledModule {
    path: &'static str,
    text: &'static str,
    prelude_name: Option<&'static str>,
}

const STD_ROOT: BundledModule = BundledModule {
    path: "std/mod.eel",
    text: include_str!("../std/mod.eel"),
    prelude_name: None,
};
const STD_IO: BundledModule = BundledModule {
    path: "std/io.eel",
    text: include_str!("../std/io.eel"),
    prelude_name: Some("io"),
};
const BUNDLED_MODULES: &[BundledModule] = &[STD_ROOT, STD_IO];

pub struct Imports<'src> {
    options: RunOptions,
    bundled: HashMap<&'static str, Struct<'src>>,
    io_constructors: Option<IoConstructors<'src>>,
    modules: HashMap<PathBuf, Struct<'src>>,
    resolved_paths: HashMap<PathBuf, PathBuf>,
}

impl<'src> Imports<'src> {
    pub fn new(options: RunOptions) -> Self {
        Self {
            options,
            bundled: HashMap::new(),
            io_constructors: None,
            modules: HashMap::new(),
            resolved_paths: HashMap::new(),
        }
    }

    pub fn initial_env(&mut self, sources: &mut SourceMap<'src>) -> Result<Env<'src>, Diagnostic> {
        let mut env = builtin::env();
        if self.options.std_enabled && self.options.prelude_enabled {
            for &bundled in BUNDLED_MODULES {
                if let Some(name) = bundled.prelude_name {
                    let module = self.load_bundled(sources, bundled, None)?;
                    env.insert_mut(name, Rc::new(Value::Struct(module)));
                }
            }
        }
        Ok(env)
    }

    pub fn io_constructors(&self) -> Option<IoConstructors<'src>> {
        self.io_constructors
    }

    fn load_bundled(
        &mut self,
        sources: &mut SourceMap<'src>,
        BundledModule { path, text, .. }: BundledModule,
        imported_at: Option<Span>,
    ) -> Result<Struct<'src>, Diagnostic> {
        if let Some(module) = self.bundled.get(path) {
            return Ok(module.clone());
        }

        let (directory, _) = path.rsplit_once('/').unwrap();
        let source = sources.add(path.into(), SourceOrigin::Bundled(directory), text.into());
        let module = parse_module(source, imported_at)?;

        if path == STD_IO.path {
            self.io_constructors = Some(IoConstructors::from_module(&module)?);
        }
        self.bundled.insert(path, module.clone());
        Ok(module)
    }

    pub fn load(
        &mut self,
        sources: &mut SourceMap<'src>,
        name: &str,
        span: Span,
    ) -> Result<Struct<'src>, Diagnostic> {
        if name == "std" {
            if !self.options.std_enabled {
                return Err(Diagnostic::new(
                    span,
                    "Cannot load `std`: bundled standard library is disabled (--no-std)",
                ));
            }

            return self.load_bundled(sources, STD_ROOT, Some(span));
        }

        // A `mod` inside an exported function still uses its defining file,
        // and a bundled module never resolves a child on the local filesystem.
        let directory = match sources.origin(span) {
            SourceOrigin::Bundled(directory) => {
                let file = format!("{directory}/{name}.eel");
                let index = format!("{directory}/{name}/mod.eel");
                let module = BUNDLED_MODULES
                    .iter()
                    .find(|module| module.path == file || module.path == index)
                    .ok_or_else(|| {
                        Diagnostic::new(
                            span,
                            format!("Unknown bundled module `{directory}/{name}`"),
                        )
                    })?;
                return self.load_bundled(sources, *module, Some(span));
            }
            SourceOrigin::File(path) => path.parent().unwrap_or_else(|| Path::new("")),
            SourceOrigin::Repl => Path::new(""),
        };

        let base = directory.join(name);
        if let Some(canonical) = self.resolved_paths.get(&base) {
            return Ok(self.modules[canonical].clone());
        }

        let file = base.with_extension("eel");
        let index = base.join("mod.eel");
        let requested = match (is_module_file(&file, span)?, is_module_file(&index, span)?) {
            (true, false) => file,
            (false, true) => index,
            (false, false) => {
                return Err(Diagnostic::new(
                    span,
                    format!(
                        "Module `{name}` not found: expected `{}` or `{}`",
                        file.display(),
                        index.display()
                    ),
                ));
            }
            (true, true) => {
                return Err(Diagnostic::new(
                    span,
                    format!(
                        "Ambiguous module `{name}`: both `{}` and `{}` exist",
                        file.display(),
                        index.display()
                    ),
                ));
            }
        };

        let read_error = |error| {
            Diagnostic::new(
                span,
                format!("Failed to read module `{}`: {error}", requested.display()),
            )
        };

        let canonical = fs::canonicalize(&requested).map_err(read_error)?;
        let module = if let Some(module) = self.modules.get(&canonical) {
            module.clone()
        } else {
            let text = fs::read_to_string(&canonical).map_err(read_error)?;
            let source = sources.add(
                requested.to_string_lossy().into_owned(),
                SourceOrigin::File(canonical.clone()),
                text,
            );

            let module = parse_module(source, Some(span))?;
            self.modules.insert(canonical.clone(), module.clone());
            module
        };

        self.resolved_paths.insert(base, canonical);
        Ok(module)
    }
}

fn is_module_file(path: &Path, span: Span) -> Result<bool, Diagnostic> {
    match fs::metadata(path) {
        Ok(metadata) => Ok(metadata.is_file()),
        Err(error)
            if matches!(
                error.kind(),
                io::ErrorKind::NotFound | io::ErrorKind::NotADirectory
            ) =>
        {
            Ok(false)
        }
        Err(error) => Err(Diagnostic::new(
            span,
            format!("Failed to inspect module `{}`: {error}", path.display()),
        )),
    }
}

fn parse_module<'src>(
    source: &Source<'src>,
    imported_at: Option<Span>,
) -> Result<Struct<'src>, Diagnostic> {
    let import_error = |diagnostic: Diagnostic| match imported_at {
        Some(span) => diagnostic.with_related(span, "Imported here"),
        None => diagnostic,
    };

    let tokens = source
        .lex()
        .map_err(|errors| import_error(errors.into_iter().next().unwrap()))?;
    let (expr, _) = parse::expr_and_item_parsers();
    let syntax = expr
        .parse(tokens.as_slice().map(source.eof(), Spanned::as_parts))
        .into_result()
        .map_err(|errors| import_error(errors.into_iter().next().unwrap().into()))?;

    Ok(Struct {
        ctor: DefinitionId::Module((syntax.span.start..syntax.span.start).into()),
        name: None,
        body: Rc::new(fixity::resolve(syntax, &[])),
        args: Rc::default(),
        applied_env: builtin::env(),
        param_names: Rc::default(),
    })
}
