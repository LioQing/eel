use std::{
    cell::OnceCell,
    fmt,
    io::{self, Write},
    ops::Range,
    path::PathBuf,
};

use ariadne::{Cache, Color, Label, Report, ReportKind, Source as ReportSource};
use chumsky::prelude::*;
use typed_arena::Arena;

use crate::lang::{
    declare::{Span, Spanned, Token},
    diagnostic::Diagnostic,
    lex,
};

fn offset_span(span: Span, offset: usize) -> Span {
    (span.start + offset..span.end + offset).into()
}

pub enum SourceOrigin {
    File(PathBuf),
    Bundled(&'static str),
    Repl,
}

pub struct Source<'src> {
    name: String,
    origin: SourceOrigin,
    text: &'src str,
    start: usize,
    report_source: OnceCell<ReportSource<&'src str>>,
}

impl<'src> Source<'src> {
    pub fn eof(&self) -> Span {
        let end = self.start + self.text.len();
        (end..end).into()
    }

    pub fn lex(&self) -> Result<Vec<Spanned<Token<'src>>>, Vec<Diagnostic>> {
        // Convert local lexer offsets before returning them to the caller.
        let mut tokens = lex::lexer()
            .parse(self.text)
            .into_result()
            .map_err(|errors| {
                errors
                    .into_iter()
                    .map(|error| Diagnostic::from_rich(error, |span| offset_span(span, self.start)))
                    .collect::<Vec<_>>()
            })?;
        for token in &mut tokens {
            token.span = offset_span(token.span, self.start);
        }
        Ok(tokens)
    }

    fn report_source(&self) -> &ReportSource<&'src str> {
        self.report_source
            .get_or_init(|| ReportSource::from(self.text))
    }

    fn char_offset(&self, offset: usize) -> usize {
        let report = self.report_source();
        match report.get_byte_line(offset) {
            Some((line, _, column)) => {
                line.offset() + self.text[offset - column..offset].chars().count()
            }
            None => report.len(),
        }
    }
}

// The index identifies the source independently of its display name.
type SourceId<'a> = (usize, &'a str);

/// Gives each source a disjoint byte range so saved AST spans still identify
/// their source even when evaluated by later REPL input.
pub struct SourceMap<'src> {
    arena: &'src Arena<String>,
    entries: Vec<Source<'src>>,
}

impl<'src> SourceMap<'src> {
    pub fn new(arena: &'src Arena<String>) -> Self {
        Self {
            arena,
            entries: Vec::new(),
        }
    }

    pub fn add(&mut self, name: String, origin: SourceOrigin, text: String) -> &Source<'src> {
        // Leave the previous source's zero-width EOF span in its own range.
        let start = self.entries.last().map_or(0, |source| source.eof().end + 1);
        // ASTs borrow identifiers directly from input text.
        let text = self.arena.alloc(text).as_str();
        self.entries.push(Source {
            name,
            origin,
            text,
            start,
            report_source: OnceCell::new(),
        });
        self.entries.last().unwrap()
    }

    fn source_index(&self, span: Span) -> usize {
        self.entries
            .partition_point(|source| source.start <= span.start)
            - 1
    }

    pub fn origin(&self, span: Span) -> &SourceOrigin {
        &self.entries[self.source_index(span)].origin
    }

    fn location(&self, span: Span) -> (SourceId<'_>, Range<usize>) {
        let index = self.source_index(span);
        let source = &self.entries[index];
        // Ariadne 0.5 uses character offsets for the headers of secondary
        // sources even in byte mode. Convert all labels here to keep them consistent.
        (
            (index, source.name.as_str()),
            source.char_offset(span.start - source.start)
                ..source.char_offset(span.end - source.start),
        )
    }

    pub fn write_diagnostics(
        &self,
        diagnostics: impl IntoIterator<Item = Diagnostic>,
        mut output: impl Write,
    ) -> io::Result<()> {
        for diagnostic in diagnostics {
            let primary = self.location(diagnostic.primary_span);
            let primary_label = diagnostic
                .primary_label
                .as_deref()
                .unwrap_or(&diagnostic.message);
            Report::build(ReportKind::Error, primary.clone())
                .with_message(&diagnostic.message)
                .with_label(
                    Label::new(primary)
                        .with_message(primary_label)
                        .with_color(Color::Red),
                )
                .with_labels(diagnostic.related_labels.into_iter().map(|label| {
                    Label::new(self.location(label.span))
                        .with_message(label.text)
                        .with_color(Color::Yellow)
                }))
                .finish()
                .write(self, &mut output)?;
        }
        Ok(())
    }
}

impl<'src> Cache<SourceId<'_>> for &SourceMap<'src> {
    type Storage = &'src str;

    fn fetch(
        &mut self,
        &(index, _): &SourceId<'_>,
    ) -> Result<&ReportSource<Self::Storage>, impl fmt::Debug> {
        self.entries.get(index).map(Source::report_source).ok_or(())
    }

    fn display<'a>(&self, &(_, name): &'a SourceId<'_>) -> Option<impl fmt::Display + 'a> {
        Some(name)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lang::{
        builtin,
        declare::{Env, Expr, ModuleContext, Value},
        fixity, interp, parse,
    };

    fn eval<'src>(expr: &Spanned<Expr<'src>>, env: Env<'src>) -> Result<Value<'src>, Diagnostic> {
        let mut no_module_loader = |_, span| Err(Diagnostic::new(span, "No module loader"));
        let mut modules = ModuleContext::new(&mut no_module_loader);
        interp::eval(expr, env, &mut modules)
    }

    #[test]
    fn runtime_diagnostic_uses_the_original_source_and_byte_offsets() {
        let arena = Arena::new();
        let mut sources = SourceMap::new(&arena);
        sources.add("first".into(), SourceOrigin::Repl, "0".into());
        let source = sources.add(
            "definition".into(),
            SourceOrigin::Repl,
            "fn() { // 🦀\n    missing\n}".into(),
        );
        let toks = source.lex().unwrap();
        let (expr, _) = parse::expr_and_item_parsers();
        let syntax = expr
            .parse(toks.as_slice().map(source.eof(), Spanned::as_parts))
            .unwrap();
        let closure = eval(&fixity::resolve(syntax, &[]), builtin::env()).unwrap();

        let source = sources.add("call".into(), SourceOrigin::Repl, "f().".into());
        let toks = source.lex().unwrap();
        let (expr, _) = parse::expr_and_item_parsers();
        let syntax = expr
            .parse(toks.as_slice().map(source.eof(), Spanned::as_parts))
            .unwrap();
        let env = builtin::env().insert("f", std::rc::Rc::new(closure));
        let error = eval(&fixity::resolve(syntax, &[]), env).unwrap_err();

        let mut output = Vec::new();
        sources.write_diagnostics([error], &mut output).unwrap();
        let output = String::from_utf8(output).unwrap();
        assert!(output.contains("definition:2:5"), "{output}");
        assert_eq!(output.matches("Variable `missing` not found").count(), 2);
    }

    #[test]
    fn diagnostic_renders_a_distinct_primary_label_and_multiple_related_labels() {
        let arena = Arena::new();
        let mut sources = SourceMap::new(&arena);
        let main = sources.add("main".into(), SourceOrigin::Repl, "mod bad".into());
        let import_span = (main.start..main.eof().end).into();
        let bad = sources.add("bad".into(), SourceOrigin::Repl, "let x =".into());
        let context_span = (bad.start..bad.eof().end).into();
        let mut diagnostic = Diagnostic::new(bad.eof(), "Could not parse module")
            .with_related(context_span, "While parsing this binding")
            .with_related(import_span, "Imported here");
        diagnostic.primary_label = Some("Expected an expression".into());

        let mut output = Vec::new();
        sources
            .write_diagnostics([diagnostic], &mut output)
            .unwrap();
        let output = String::from_utf8(output).unwrap();
        assert_eq!(
            output.matches("Could not parse module").count(),
            1,
            "{output}"
        );
        assert!(output.contains("bad:1:8"), "{output}");
        assert!(output.contains("Expected an expression"), "{output}");
        assert!(output.contains("While parsing this binding"), "{output}");
        assert!(output.contains("main:1:1"), "{output}");
        assert!(output.contains("Imported here"), "{output}");
    }

    #[test]
    fn lexer_returns_diagnostics_for_the_correct_source() {
        let arena = Arena::new();
        let mut sources = SourceMap::new(&arena);
        sources.add("first".into(), SourceOrigin::Repl, "0".into());
        let source = sources.add(
            "second".into(),
            SourceOrigin::Repl,
            "  9223372036854775808".into(),
        );
        let errors = source.lex().unwrap_err();
        let mut output = Vec::new();
        sources.write_diagnostics(errors, &mut output).unwrap();
        let output = String::from_utf8(output).unwrap();
        assert!(output.contains("second:1:3"), "{output}");
    }

    #[test]
    fn parser_diagnostic_at_eof_stays_with_its_source() {
        let arena = Arena::new();
        let mut sources = SourceMap::new(&arena);
        sources.add("first".into(), SourceOrigin::Repl, "0".into());
        let source = sources.add("incomplete".into(), SourceOrigin::Repl, "let x =".into());
        let toks = source.lex().unwrap();
        let (expr, _) = parse::expr_and_item_parsers();
        let errors = expr
            .parse(toks.as_slice().map(source.eof(), Spanned::as_parts))
            .into_errors();
        sources.add("next".into(), SourceOrigin::Repl, "42".into());

        let mut output = Vec::new();
        sources
            .write_diagnostics(errors.into_iter().map(Into::into), &mut output)
            .unwrap();
        let output = String::from_utf8(output).unwrap();
        assert!(output.contains("incomplete:1:8"), "{output}");
    }
}
