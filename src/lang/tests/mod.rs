use chumsky::prelude::*;

use super::{builtin, declare::*, diagnostic::Diagnostic, fixity, interp, lex, parse};

mod evaluation;
mod operators;
mod patterns;
mod primitive_members;
mod recursive_groups;
mod tuples;

fn parse_expr(src: &str) -> Result<Spanned<SyntaxExpr<'_>>, Vec<String>> {
    let tokens = lex::lexer().parse(src).unwrap();
    let (expr, _) = parse::expr_and_item_parsers();
    expr.parse(
        tokens
            .as_slice()
            .map((src.len()..src.len()).into(), Spanned::as_parts),
    )
    .into_result()
    .map_err(|errors| errors.iter().map(ToString::to_string).collect())
}

#[track_caller]
fn eval(src: &str) -> Result<Value<'_>, Diagnostic> {
    let syntax = parse_expr(src).unwrap_or_else(|errors| panic!("{src}: {errors:?}"));
    let mut no_imports = |_, span| Err(Diagnostic::new(span, "Unexpected import in language test"));
    interp::eval(
        &fixity::resolve(syntax, &[]),
        builtin::env(),
        &mut ModuleContext::new(&mut no_imports),
    )
}

#[track_caller]
fn assert_returned(src: &str, expected: i64) {
    assert_eq!(
        eval(src).unwrap(),
        Value::Prim(Prim::Int(expected)),
        "{src}"
    );
}

#[track_caller]
fn assert_error(src: &str, expected: &str) -> Diagnostic {
    let error = eval(src).unwrap_err();
    assert!(error.message.contains(expected), "{src}: {error:?}");
    error
}
