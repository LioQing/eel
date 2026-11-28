use std::{
    collections::HashMap,
    fs,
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
    source::{Source, SourceMap},
};

#[derive(Clone, Copy)]
struct BundledModule {
    path: &'static str,
    text: &'static str,
    prelude_name: Option<&'static str>,
}

const BUNDLED_MODULES: &[BundledModule] = &[BundledModule {
    path: "std/io",
    text: include_str!("../std/io.eel"),
    prelude_name: Some("io"),
}];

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

        let source = sources.add(path.into(), None, text.into());
        let module = parse_module(source, imported_at)?;

        if path == "std/io" {
            self.io_constructors = Some(IoConstructors::from_module(&module)?);
        }
        self.bundled.insert(path, module.clone());
        Ok(module)
    }

    pub fn load(
        &mut self,
        sources: &mut SourceMap<'src>,
        path: &str,
        span: Span,
    ) -> Result<Struct<'src>, Diagnostic> {
        if path.is_empty() {
            return Err(Diagnostic::new(span, "Import path cannot be empty"));
        }

        if path.starts_with("std/") {
            if !self.options.std_enabled {
                return Err(Diagnostic::new(
                    span,
                    format!(
                        "Cannot import `{path}`: bundled standard library is disabled (--no-std)"
                    ),
                ));
            }
            let module = BUNDLED_MODULES
                .iter()
                .find(|module| module.path == path)
                .ok_or_else(|| Diagnostic::new(span, format!("Unknown bundled module `{path}`")))?;
            return self.load_bundled(sources, *module, Some(span));
        }

        // Look up the source of the expression, not the source of its caller:
        // an import inside an exported function still uses its defining file.
        let directory = sources
            .path(span)
            .and_then(Path::parent)
            .unwrap_or_else(|| Path::new(""));
        let requested = directory.join(path);
        if let Some(canonical) = self.resolved_paths.get(&requested) {
            return Ok(self.modules[canonical].clone());
        }

        let read_error = |error| {
            Diagnostic::new(
                span,
                format!("Failed to read import `{}`: {error}", requested.display()),
            )
        };

        let canonical = fs::canonicalize(&requested).map_err(read_error)?;
        let module = if let Some(module) = self.modules.get(&canonical) {
            module.clone()
        } else {
            let text = fs::read_to_string(&canonical).map_err(read_error)?;
            let source = sources.add(
                requested.to_string_lossy().into_owned(),
                Some(canonical.clone()),
                text,
            );

            let module = parse_module(source, Some(span))?;
            self.modules.insert(canonical.clone(), module.clone());
            module
        };

        self.resolved_paths.insert(requested, canonical);
        Ok(module)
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
