use chumsky::prelude::*;

use super::{builtin, declare::*, diagnostic::Diagnostic, fixity, interp, lex, parse};

mod evaluation;
mod operators;
mod patterns;
mod primitive_members;
mod recursive_groups;
mod templates;
mod tuples;

pub(super) fn parse_expr(src: &str) -> Result<Spanned<SyntaxExpr<'_>>, Vec<String>> {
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

fn ops_scope<'src>() -> (Env<'src>, Vec<OpSpec<'src>>) {
    let syntax = parse_expr(include_str!("../../std/ops.eel")).unwrap();
    let mut expr = fixity::resolve(syntax, &[]);
    builtin::mark_operator_forwarders(&mut expr.value);
    let mut env = builtin::env();
    let Expr::LetRec(LetRec { bindings, .. }) = expr.value else {
        panic!("Expected a group of operator definitions");
    };
    interp::bind_rec_group(&bindings, &mut env).unwrap();
    (
        env,
        bindings
            .iter()
            .map(|binding| binding.binder.value.into())
            .collect(),
    )
}

pub(super) fn ops_env<'src>() -> Env<'src> {
    ops_scope().0
}

pub(super) fn ops_specs<'src>() -> Vec<OpSpec<'src>> {
    thread_local! {
        static OPS_SPECS: Vec<OpSpec<'static>> = ops_scope().1;
    }
    OPS_SPECS.with(Clone::clone)
}

#[track_caller]
fn eval(src: &str) -> Result<Value<'_>, Diagnostic> {
    let syntax = parse_expr(src).unwrap_or_else(|errors| panic!("{src}: {errors:?}"));
    let (mut env, specs) = ops_scope();
    // These tests don't load modules. Supply the constructor for tuple syntax;
    // the bundled constructor and its fields are tested through the runner.
    let ctor = Spanned::new(
        Expr::Fn(FnExpr {
            params: Spanned::new(vec![], usize::MAX..usize::MAX),
            body: Spanned::new(Expr::Lit(Value::Prim(Prim::Unit)), 0..0).into(),
        }),
        0..0,
    );
    let mut tuple_env = Env::new();
    builtin::tuple::install(&mut tuple_env);
    interp::bind(
        &Spanned::new(Patt::Var("Tuple".into()), 0..0),
        &ctor,
        &mut tuple_env,
    )
    .unwrap();
    env.insert_mut(builtin::tuple::literal::CTOR, tuple_env["Tuple"].clone());
    interp::eval(&fixity::resolve(syntax, &specs), env)
}

#[track_caller]
pub(super) fn assert_returned(src: &str, expected: i64) {
    assert_eq!(
        eval(src).unwrap(),
        Value::Prim(Prim::Int(expected)),
        "{src}"
    );
}

#[track_caller]
pub(super) fn assert_error(src: &str, expected: &str) -> Diagnostic {
    let error = eval(src).unwrap_err();
    assert!(error.message.contains(expected), "{src}: {error:?}");
    error
}
