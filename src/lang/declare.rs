pub use std::fmt;
use std::rc::Rc;

use chumsky::span::SimpleSpan;

use super::diagnostic::Diagnostic;

mod fixity;
mod interp;
mod lex;
mod parse;

pub use fixity::*;
pub use interp::*;
pub use lex::*;
pub use parse::*;

pub type Span = SimpleSpan;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Spanned<T> {
    pub value: T,
    pub span: Span,
}

impl<T> Spanned<T> {
    pub fn new(value: T, span: impl Into<Span>) -> Self {
        Self {
            value,
            span: span.into(),
        }
    }

    pub fn as_parts(&self) -> (&T, &Span) {
        (&self.value, &self.span)
    }

    pub fn map<U>(self, f: impl FnOnce(T) -> U) -> Spanned<U> {
        Spanned::new(f(self.value), self.span)
    }
}

#[allow(dead_code)] // trait only used by tests
pub trait SpanlessPartialEq {
    fn spanless_eq(&self, other: &Self) -> bool;
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Spanned<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.value.spanless_eq(&other.value)
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Box<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.as_ref().spanless_eq(other.as_ref())
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Rc<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.as_ref().spanless_eq(other.as_ref())
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Vec<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().zip(other.iter()).all(|(l, r)| l.spanless_eq(r))
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Option<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Some(l), Some(r)) => l.spanless_eq(r),
            (None, None) => true,
            _ => false,
        }
    }
}

impl SpanlessPartialEq for &str {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.eq(other)
    }
}

fn fmt_tuple(
    f: &mut fmt::Formatter<'_>,
    elements: impl ExactSizeIterator<Item = impl fmt::Display>,
) -> fmt::Result {
    let singleton = elements.len() == 1;
    write!(f, "(")?;
    for (index, element) in elements.enumerate() {
        if index > 0 {
            write!(f, ", ")?;
        }
        write!(f, "{element}")?;
    }
    if singleton {
        write!(f, ",")?;
    }
    write!(f, ")")
}

fn fmt_array(
    f: &mut fmt::Formatter<'_>,
    elements: impl Iterator<Item = impl fmt::Display>,
) -> fmt::Result {
    f.write_str("[")?;
    for (index, element) in elements.enumerate() {
        if index > 0 {
            f.write_str(", ")?;
        }
        write!(f, "{element}")?;
    }
    f.write_str("]")
}

fn fmt_let_rec<'src>(
    f: &mut fmt::Formatter<'_>,
    bindings: &[RecBinding<'src, SyntaxExpr<'src>>],
) -> fmt::Result {
    write!(f, "let {{")?;
    for binding in bindings {
        write!(f, " {} = ", binding.binder.value)?;
        match &binding.init.value {
            SyntaxExpr::Fn(FnExpr {
                params,
                body,
                self_name,
            }) => {
                fmt_fn_head(f, params, *self_name)?;
                write!(f, " {{ {} }}", body.value)?;
            }
            init => write!(f, "{init}")?,
        }
        write!(f, ";")?;
    }
    write!(f, " }}")
}

fn fmt_fn_head(
    f: &mut fmt::Formatter<'_>,
    params: &Params<'_>,
    self_name: Option<&str>,
) -> fmt::Result {
    write!(f, "fn(")?;
    for (index, param) in params.value.iter().enumerate() {
        if index > 0 {
            write!(f, ", ")?;
        }
        write!(f, "{}", param.value)?;
    }
    write!(f, ")")?;
    fmt_self_alias(f, self_name)
}

fn fmt_self_alias(f: &mut fmt::Formatter<'_>, self_name: Option<&str>) -> fmt::Result {
    if let Some(name) = self_name {
        write!(f, " as {name}")?;
    }
    Ok(())
}
