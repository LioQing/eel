use chumsky::prelude::*;

use super::{builtin, declare::*, diagnostic::Diagnostic, fixity, interp, lex, parse};

mod arrays;
mod evaluation;
mod modules;
mod operators;
mod patterns;
mod primitive_members;
mod recursive_groups;
mod templates;
mod tuples;

pub fn parse_expr(src: &str) -> Result<Spanned<SyntaxExpr<'_>>, Vec<String>> {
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

fn bundled_expr(src: &str, offset: usize) -> Spanned<Expr<'_>> {
    // Keep the bundled signature spans separate from test input spans.
    let mut tokens = lex::lexer().parse(src).unwrap();
    for token in &mut tokens {
        token.span = (token.span.start + offset..token.span.end + offset).into();
    }

    let (expr, _) = parse::expr_and_item_parsers();
    let end = src.len() + offset;
    let syntax = parse::with_imports(expr)
        .parse(tokens.as_slice().map((end..end).into(), Spanned::as_parts))
        .unwrap();
    fixity::resolve(syntax.body, &[])
}

fn bind_cmp(env: &mut Env<'_>) {
    let mut cmp = bundled_expr(include_str!("../../std/cmp.eel"), 3_000_000);
    builtin::mark_comparison_forwarders(&mut cmp.value);
    let Expr::LetRec(group) = &cmp.value else {
        panic!("Expected the comparison group");
    };
    interp::bind_rec_group(&group.bindings, env).unwrap();
}

pub fn primitive_env<'src>() -> Env<'src> {
    let mut expr = bundled_expr(include_str!("../../std/prim.eel"), 1_000_000);
    builtin::mark_primitive_method_bodies(&mut expr.value);

    // These tests don't load imports. Primitive field lookup evaluates
    // format_methods even when the requested method isn't to_str.
    let mut private = builtin::env();
    let fmt = bundled_expr(include_str!("../../std/fmt.eel"), 2_000_000);
    let Expr::LetRec(group) = &fmt.value else {
        panic!("Expected the format_methods group");
    };
    interp::bind_rec_group(&group.bindings, &mut private).unwrap();
    builtin::prim::install_intrinsics(&mut private);
    bind_cmp(&mut private);
    let mut tail = &expr;
    while let Expr::Let(binding) = &tail.value {
        interp::bind(&binding.patt, &binding.init, &mut private).unwrap();
        tail = &binding.body;
    }
    let Expr::LetRec(LetRec { bindings, .. }) = &tail.value else {
        panic!("Expected a group of primitive method factories");
    };
    let integral = fixity::resolve(parse_expr("#{Int() | Uint()}").unwrap(), &[]);
    interp::bind(&"Integral".into(), &integral, &mut private).unwrap();
    interp::bind_rec_group(bindings, &mut private).unwrap();

    let mut env = builtin::env();
    for (ty, key, name) in builtin::prim::METHOD_FACTORIES {
        let ctor = ty.constructor_name();
        env.insert_mut(ctor, private[ctor].clone());
        env.insert_mut(key, private[name].clone());
    }
    env
}

fn ops_scope<'src>() -> (Env<'src>, Vec<OpSpec<'src>>) {
    let mut expr = bundled_expr(include_str!("../../std/ops.eel"), 4_000_000);
    builtin::mark_operator_forwarders(&mut expr.value);

    let mut env = primitive_env();
    // The operator helper needs primitive field lookup in its captured scope.
    let mut private = env.clone();
    bind_cmp(&mut private);
    env.insert_mut("cmp", private["cmp"].clone());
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

pub fn ops_env<'src>() -> Env<'src> {
    ops_scope().0
}

pub fn ops_specs<'src>() -> Vec<OpSpec<'src>> {
    thread_local! {
        static OPS_SPECS: Vec<OpSpec<'static>> = ops_scope().1;
    }
    OPS_SPECS.with(Clone::clone)
}

#[track_caller]
fn eval(src: &str) -> Result<Value<'_>, Diagnostic> {
    let syntax = parse_expr(src).unwrap_or_else(|errors| panic!("{src}: {errors:?}"));
    let (mut env, specs) = ops_scope();

    // These tests don't load modules. Supply minimal literal constructors;
    // the bundled constructors and their fields are tested through the runner.
    for (key, name, id, install) in [
        (
            builtin::tuple::literal::CTOR,
            "Tuple",
            usize::MAX,
            builtin::tuple::install as fn(&mut Env<'_>),
        ),
        (
            builtin::array::literal::CTOR,
            "Array",
            usize::MAX - 1,
            builtin::array::install,
        ),
    ] {
        let ctor = Spanned::new(
            Expr::Fn(FnExpr {
                self_name: None,
                params: Spanned::new(Vec::new(), id..id),
                body: Spanned::new(Expr::Lit(Value::Prim(Prim::Unit)), 0..0).into(),
            }),
            0..0,
        );
        let mut scope = Env::new();
        install(&mut scope);
        interp::bind(&name.into(), &ctor, &mut scope).unwrap();
        env.insert_mut(key, scope[name].clone());
    }

    interp::eval(&fixity::resolve(syntax, &specs), env)
}

#[track_caller]
pub fn assert_returned(src: &str, expected: i64) {
    assert_eq!(
        eval(src).unwrap(),
        Value::Prim(Prim::Int(expected)),
        "{src}"
    );
}

#[track_caller]
pub fn assert_error(src: &str, expected: &str) -> Diagnostic {
    let error = eval(src).unwrap_err();
    assert!(error.message.contains(expected), "{src}: {error:?}");
    error
}
