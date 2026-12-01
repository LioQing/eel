use std::{
    fmt, io,
    path::{Path, PathBuf},
};

use chumsky::prelude::*;

use crate::{
    RunOptions,
    lang::{
        declare::{Prim, Spanned, Value},
        diagnostic::Diagnostic,
        fixity, parse,
    },
};

use super::{
    imports::Imports,
    io_action::{self, ActionError},
    source::{SourceMap, SourceOrigin},
};

#[derive(Debug)]
pub enum RunError {
    Source { filename: PathBuf, error: io::Error },
    Lex,
    Parse,
    Runtime,
    InvalidExitCode,
    Output(io::Error),
}

impl fmt::Display for RunError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Source { filename, error } => {
                write!(
                    f,
                    "Failed to read source file `{}`: {error}",
                    filename.display()
                )
            }
            Self::Lex => f.write_str("Lexing failed"),
            Self::Parse => f.write_str("Parsing failed"),
            Self::Runtime => f.write_str("Evaluation failed"),
            Self::InvalidExitCode => f.write_str("Invalid program exit code"),
            Self::Output(error) => write!(f, "Failed to write interpreter output: {error}"),
        }
    }
}

impl std::error::Error for RunError {
    fn source(&self) -> Option<&(dyn std::error::Error + 'static)> {
        match self {
            Self::Source { error, .. } | Self::Output(error) => Some(error),
            _ => None,
        }
    }
}

pub fn run(filename: &Path, options: RunOptions) -> Result<u8, RunError> {
    let src = std::fs::read_to_string(filename).map_err(|error| RunError::Source {
        filename: filename.to_path_buf(),
        error,
    })?;

    let arena = typed_arena::Arena::new();
    let mut sources = SourceMap::new(&arena);
    let path = std::fs::canonicalize(filename).unwrap_or_else(|_| filename.to_path_buf());
    let source = sources.add(
        filename.to_string_lossy().into_owned(),
        SourceOrigin::File(path),
        src,
    );
    let toks = match source.lex() {
        Ok(toks) => toks,
        Err(errors) => {
            sources
                .write_diagnostics(errors, io::stderr().lock())
                .map_err(RunError::Output)?;
            return Err(RunError::Lex);
        }
    };
    let eoi = source.eof();

    let (expr, _) = parse::expr_and_item_parsers();
    let (syntax, parse_errs) = parse::with_imports(expr)
        .parse(toks.as_slice().map(eoi, Spanned::as_parts))
        .into_output_errors();

    if !parse_errs.is_empty() {
        sources
            .write_diagnostics(parse_errs.into_iter().map(Into::into), io::stderr().lock())
            .map_err(RunError::Output)?;
        return Err(RunError::Parse);
    }

    let unit = syntax.ok_or(RunError::Parse)?;
    let mut output = io::stdout().lock();
    let mut diagnostics = io::stderr().lock();

    let mut imports = Imports::new(options);
    let (env, specs) = match imports
        .initial_scope(&mut sources, None)
        .and_then(|(env, specs)| imports.install(&mut sources, unit.imports, env, specs))
    {
        Ok(scope) => scope,
        Err(error) => {
            sources
                .write_diagnostics([error], &mut diagnostics)
                .map_err(RunError::Output)?;
            return Err(RunError::Runtime);
        }
    };

    let expr = fixity::resolve(unit.body, &specs);
    let result = io_action::eval_and_run(
        &expr,
        env,
        imports.io_constructors(),
        &mut output,
        &mut diagnostics,
    );

    let value = match result {
        Ok(value) => value,
        Err(ActionError::Output(error)) => return Err(RunError::Output(error)),
        Err(ActionError::Diagnostic(error)) => {
            sources
                .write_diagnostics([error], &mut diagnostics)
                .map_err(RunError::Output)?;
            return Err(RunError::Runtime);
        }
    };

    let message = match value {
        Value::Prim(Prim::Unit) => return Ok(0),
        Value::Prim(Prim::Int(code)) => match u8::try_from(code) {
            Ok(code) => return Ok(code),
            Err(_) => format!("Expected exit code to be in 0..=255, but got {code}"),
        },
        Value::Prim(Prim::Uint(code)) => match u8::try_from(code) {
            Ok(code) => return Ok(code),
            Err(_) => format!("Expected exit code to be in 0..=255, but got {code}"),
        },
        _ => "Expected an integer exit code or `unit`".into(),
    };

    sources
        .write_diagnostics([Diagnostic::new(expr.span, message)], &mut diagnostics)
        .map_err(RunError::Output)?;

    Err(RunError::InvalidExitCode)
}
