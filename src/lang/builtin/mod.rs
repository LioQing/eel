pub mod array;
pub mod collections;
pub mod fmt;
pub mod iter;
pub mod prim;
mod spans;
pub mod str;
pub mod tuple;

use std::{io::Write, rc::Rc};

use super::{declare::*, diagnostic::Diagnostic, interp};

pub use spans::{
    mark_comparison_forwarders, mark_operator_forwarders, mark_primitive_method_bodies, with_span,
};

pub fn env<'src>() -> Env<'src> {
    let error = intrinsic(
        "error",
        Env::new(),
        &["message"],
        Expr::Builtin(|expr, env| {
            let message = match env.get("message").map(ValueRef::as_ref) {
                Some(Value::Struct(value)) => str::contents(value),
                Some(Value::Native(NativeValue::Str(text))) => Some(text.as_str()),
                _ => None,
            }
            .ok_or_else(|| Diagnostic::new(expr.span, "Expected a Str error message"))?;
            Err(Diagnostic::new(expr.span, message))
        }),
    );

    let inspect = intrinsic(
        "inspect",
        Env::new(),
        &["value"],
        Expr::Builtin(|expr, env| {
            let value = &env["value"];
            writeln!(std::io::stdout().lock(), "{value}").map_err(|err| {
                Diagnostic::new(expr.span, format!("Failed to write to stdout: {err}"))
            })?;
            Ok(value.as_ref().clone())
        }),
    );

    Env::new().insert("error", error).insert("inspect", inspect)
}

fn intrinsic<'src>(
    name: &'static str,
    env: Env<'src>,
    params: &[&'static str],
    body: Expr<'src>,
) -> ValueRef<'src> {
    let params = params
        .iter()
        .map(|name| Spanned::new(Patt::Var(Binder { name, fixity: None }), 0..0))
        .collect();

    ValueRef::new(closure(
        name,
        DefinitionId::Builtin(name),
        env,
        params,
        ClosureCode::Body(Rc::new(Spanned::new(body, 0..0))),
        None,
    ))
}

fn integer_arg(value: Option<&ValueRef<'_>>, span: Span) -> Result<i128, Diagnostic> {
    match value.map(ValueRef::as_ref) {
        Some(Value::Prim(Prim::Int(n))) => Ok(i128::from(*n)),
        Some(Value::Prim(Prim::Uint(n))) => Ok(i128::from(*n)),
        _ => Err(Diagnostic::new(span, "Expected an integer")),
    }
}

fn index_arg(env: &Env<'_>, span: Span) -> Result<Option<usize>, Diagnostic> {
    Ok(usize::try_from(integer_arg(env.get("index"), span)?).ok())
}

fn count_arg(env: &Env<'_>, span: Span) -> Result<usize, Diagnostic> {
    let count = integer_arg(env.get("count"), span)?;
    Ok(usize::try_from(count.max(0)).unwrap_or(usize::MAX))
}

// The bundled wrappers supply literal booleans for private operation flags.
fn flag(env: &Env<'_>, name: &str) -> bool {
    matches!(env[name].as_ref(), Value::Prim(Prim::Bool(true)))
}

fn wrap_ordering<'src>(
    order: std::cmp::Ordering,
    env: &Env<'src>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    use std::cmp::Ordering::*;
    let name = match order {
        Less => "less",
        Equal => "equal",
        Greater => "greater",
    };
    let wrapper = interp::lookup_binding(env, name, span)?;
    let Some(Value::Definition(Definition::Function(wrapper))) = wrapper.as_deref() else {
        return Err(Diagnostic::new(span, "Expected an Ordering wrapper"));
    };
    interp::eval_struct(&interp::apply_nullary_closure(wrapper, span)?, span)
}

pub fn wrap_option<'src>(
    value: Option<ValueRef<'src>>,
    env: &Env<'src>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    if let Some(value) = value {
        let Some(some) =
            interp::lookup_binding(env, "some", span)?.filter(|v| v.arity() == Some(1))
        else {
            return Err(Diagnostic::new(span, "Expected an Option wrapper"));
        };

        interp::eval_unary_function(&some, value, span)
    } else {
        let none = interp::lookup_binding(env, "none", span)?;
        let Some(Value::Definition(Definition::Function(none))) = none.as_deref() else {
            return Err(Diagnostic::new(span, "Expected an Option wrapper"));
        };

        let applied = interp::apply_nullary_closure(none, span)?;
        interp::eval_struct(&applied, span)
    }
}

fn closure<'src>(
    name: &'src str,
    id: DefinitionId<'src>,
    env: Env<'src>,
    params: Vec<Spanned<Patt<'src>>>,
    code: ClosureCode<'src>,
    members: Option<ModuleRef<'src>>,
) -> Value<'src> {
    let rec_name = members.as_ref().map(|_| name);
    Value::Definition(Definition::Function(Closure {
        name: Some(name),
        group: Rc::new(RecursionGroup {
            modules: members.into_iter().map(|module| (name, module)).collect(),
            outer_env: env,
            templates: Box::default(),
            closures: Box::new([ClosureDef {
                methods: None,
                self_name: None,
                id,
                rec_name,
                params,
                code,
            }]),
        }),
        closure_index: 0,
    }))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lang::tests::{assert_error, assert_returned, parse_expr};

    pub fn spanned<T: Clone>(value: T) -> Spanned<T> {
        Spanned::new(value, 0..0)
    }

    pub fn call<'src>(
        func: Spanned<Expr<'src>>,
        args: Vec<Spanned<Expr<'src>>>,
    ) -> Spanned<Expr<'src>> {
        spanned(Expr::Call(Call {
            origin: CallOrigin::Ordinary,
            callee: Box::new(func),
            args: spanned(args),
        }))
    }

    pub fn evaluate(operand: Spanned<Expr<'_>>) -> Spanned<Expr<'_>> {
        spanned(Expr::Eval(Eval::new(operand, None)))
    }

    pub fn var(name: &str, span: std::ops::Range<usize>) -> Spanned<Expr<'_>> {
        Spanned::new(Expr::Var(name), span)
    }

    pub fn op<'src>(
        lhs: Spanned<Expr<'src>>,
        op: Spanned<Expr<'src>>,
        rhs: Spanned<Expr<'src>>,
    ) -> Expr<'src> {
        let span = Span::from(lhs.span.start..rhs.span.end);
        let call = Expr::Call(Call {
            origin: CallOrigin::Infix,
            callee: Box::new(op),
            args: Spanned::new(vec![lhs, rhs], span),
        });
        Expr::Eval(Eval::new(Spanned::new(call, span), None))
    }

    pub fn binding<'src>(
        name: &'src str,
        init: Spanned<Expr<'src>>,
        body: Spanned<Expr<'src>>,
    ) -> Expr<'src> {
        Expr::Let(Let {
            patt: Box::new(Spanned::new(Patt::Var(name.into()), init.span)),
            init: Box::new(init),
            body: Box::new(body),
        })
    }

    pub fn function<'src>(
        params: Spanned<Vec<&'src str>>,
        body: Spanned<Expr<'src>>,
    ) -> Expr<'src> {
        Expr::Fn(FnExpr {
            self_name: None,
            params: {
                let span = params.span;
                params.map(|ps| {
                    ps.into_iter()
                        .map(|p| Spanned::new(Patt::Var(p.into()), span))
                        .collect()
                })
            },
            body: Rc::new(body),
        })
    }

    #[test]
    fn test_eel_builtin_marks_internal_body() {
        let ast = crate::lang::fixity::resolve(parse_expr("a + b").unwrap(), &[]);
        let value = closure(
            "b",
            DefinitionId::Builtin("b"),
            Env::new(),
            vec!["a".into(), "b".into()],
            ClosureCode::Body(Rc::new(Spanned::new(ast.value, 0..0))),
            None,
        );
        let expected = spanned(op(var("a", 0..1), var("+", 2..3), var("b", 4..5)));
        assert_eq!(
            value,
            Value::Definition(Definition::Function(Closure {
                name: Some("b"),
                group: Rc::new(RecursionGroup {
                    modules: Default::default(),
                    outer_env: Default::default(),
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        methods: None,
                        self_name: None,
                        id: DefinitionId::Builtin("b"),
                        rec_name: None,
                        params: vec!["a".into(), "b".into()],
                        code: ClosureCode::Body(Rc::new(expected)),
                    }]),
                }),
                closure_index: 0,
            }))
        );
    }

    #[test]
    fn test_error_reports_a_runtime_error_only_when_forced() {
        assert_returned(r#"let pending = error("not raised"); 42"#, 42);

        let source = r#"let fail = fn() { error("something failed"). }; fail()."#;
        let diagnostic = assert_error(source, "something failed");
        assert_eq!(&source[diagnostic.primary_span.into_range()], "error");
    }

    #[test]
    fn test_error_requires_a_string_message() {
        assert_error("error().", "Expected 1 arguments for function `error`");
        assert_error("error(42).", "Expected a Str error message");
    }
}
