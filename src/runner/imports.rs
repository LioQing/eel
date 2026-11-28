use std::{
    collections::HashMap,
    fs,
    path::{Path, PathBuf},
    rc::Rc,
};

use chumsky::prelude::*;

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic, fixity, parse};

use super::source::SourceMap;

#[derive(Default)]
pub struct Imports<'src> {
    modules: HashMap<PathBuf, Struct<'src>>,
    resolved_paths: HashMap<PathBuf, PathBuf>,
}

impl<'src> Imports<'src> {
    pub fn load(
        &mut self,
        sources: &mut SourceMap<'src>,
        path: &str,
        span: Span,
    ) -> Result<Struct<'src>, Diagnostic> {
        if path.is_empty() {
            return Err(Diagnostic::new(span, "Import path cannot be empty"));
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

            let import_error =
                |diagnostic: Diagnostic| diagnostic.with_related(span, "Imported here");

            let tokens = source
                .lex()
                .map_err(|errors| import_error(errors.into_iter().next().unwrap()))?;
            let (expr, _) = parse::expr_and_item_parsers();
            let syntax = expr
                .parse(tokens.as_slice().map(source.eof(), Spanned::as_parts))
                .into_result()
                .map_err(|errors| import_error(errors.into_iter().next().unwrap().into()))?;

            // The wrapper has no parameters or captures other than built-ins.
            // Keep the body suspended, just as for a regular zero-argument call.
            let module = Struct {
                ctor: DefinitionId::Module((syntax.span.start..syntax.span.start).into()),
                name: None,
                body: Rc::new(fixity::resolve(syntax, &[])),
                args: Rc::default(),
                applied_env: builtin::env(),
                param_names: Rc::default(),
            };

            self.modules.insert(canonical.clone(), module.clone());
            module
        };

        self.resolved_paths.insert(requested, canonical);
        Ok(module)
    }
}
