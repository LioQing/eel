use std::fmt;

use chumsky::error::Rich;

use super::declare::Span;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Diagnostic {
    /// Heading of the report.
    pub message: String,
    pub primary_span: Span,
    /// Text at the primary span. If absent, render `message` there.
    pub primary_label: Option<String>,
    pub related_labels: Vec<SourceLabel>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceLabel {
    pub span: Span,
    pub text: String,
}

impl Diagnostic {
    pub fn new(span: Span, message: impl Into<String>) -> Self {
        Self {
            message: message.into(),
            primary_span: span,
            primary_label: None,
            related_labels: Vec::new(),
        }
    }

    pub fn with_related(mut self, span: Span, text: impl Into<String>) -> Self {
        if span != self.primary_span {
            self.related_labels.push(SourceLabel {
                span,
                text: text.into(),
            });
        }
        self
    }

    pub fn from_rich(error: Rich<'_, impl fmt::Display>, map_span: impl Fn(Span) -> Span) -> Self {
        Self {
            message: error.to_string(),
            primary_span: map_span(*error.span()),
            primary_label: Some(error.reason().to_string()),
            related_labels: error
                .contexts()
                .map(|(label, span)| SourceLabel {
                    span: map_span(*span),
                    text: format!("while parsing this {label}"),
                })
                .collect(),
        }
    }
}

impl<T: fmt::Display> From<Rich<'_, T>> for Diagnostic {
    fn from(error: Rich<'_, T>) -> Self {
        Self::from_rich(error, std::convert::identity)
    }
}

#[cfg(test)]
mod tests {
    use chumsky::prelude::*;

    use super::*;

    #[test]
    fn rich_diagnostic_keeps_context_when_adding_a_related_label() {
        let parser = just::<_, _, extra::Err<Rich<'_, char>>>('a')
            .then(just('b'))
            .labelled("pair")
            .as_context();
        let error = parser.parse("ac").into_errors().pop().unwrap();
        let message = error.to_string();
        let reason = error.reason().to_string();
        assert_ne!(message, reason);

        let diagnostic =
            Diagnostic::from_rich(error, |span| (span.start + 10..span.end + 10).into())
                .with_related((0..4).into(), "Imported here");

        assert_eq!(diagnostic.message, message);
        assert_eq!(diagnostic.primary_label.as_deref(), Some(reason.as_str()));
        assert_eq!(diagnostic.primary_span, (11..12).into());
        assert_eq!(
            diagnostic.related_labels,
            [
                SourceLabel {
                    span: (10..11).into(),
                    text: "while parsing this pair".into(),
                },
                SourceLabel {
                    span: (0..4).into(),
                    text: "Imported here".into(),
                },
            ],
        );
    }
}
