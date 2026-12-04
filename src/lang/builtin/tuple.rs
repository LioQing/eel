use std::rc::Rc;

use super::intrinsic;
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DATA: &str = "__tuple_data";

pub mod literal {
    use super::*;

    // Must contain space to avoid colliding with user-defined names.
    pub const CTOR: &str = "tuple literal constructor";

    pub fn create<'src>(
        elements: Rc<[Rc<Value<'src>>]>,
        env: &Env<'src>,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let Some(Value::Closure(ctor)) = env.get(CTOR).map(Rc::as_ref) else {
            return Err(Diagnostic::new(span, "Tuple constructor unavailable"));
        };

        let mut applied = interp::apply_nullary_closure(ctor, span)?;
        set_backing(&mut applied, elements);
        Ok(Value::Struct(applied))
    }
}

fn backing<'a, 'src>(value: Option<&'a Rc<Value<'src>>>) -> Option<&'a [Rc<Value<'src>>]> {
    match value.map(Rc::as_ref) {
        Some(Value::Native(NativeValue::Tuple(elements))) => Some(elements),
        _ => None,
    }
}

fn require_backing<'a, 'src>(
    value: Option<&'a Rc<Value<'src>>>,
    span: Span,
) -> Result<&'a [Rc<Value<'src>>], Diagnostic> {
    backing(value).ok_or_else(|| Diagnostic::new(span, "Expected native Tuple backing"))
}

pub fn contents<'a, 'src>(applied: &'a Struct<'src>) -> Option<&'a [Rc<Value<'src>>]> {
    let elements = backing(applied.applied_env.get(DATA))?;
    let Some(Value::Closure(ctor)) = applied.applied_env.get("Tuple").map(Rc::as_ref) else {
        return None;
    };
    (applied.ctor == ctor.definition().id).then_some(elements)
}

fn native<'src>(elements: Rc<[Rc<Value<'src>>]>) -> Rc<Value<'src>> {
    Rc::new(Value::Native(NativeValue::Tuple(elements)))
}

fn set_backing<'src>(applied: &mut Struct<'src>, elements: Rc<[Rc<Value<'src>>]>) {
    applied.applied_env.insert_mut(DATA, native(elements));
}

/// Adds private intrinsics to the scope of the bundled std.tuple module only.
pub fn install(env: &mut Env<'_>) {
    env.insert_mut(DATA, native(Rc::default()));
    env.insert_mut(
        "__tuple_get",
        intrinsic(
            "__tuple_get",
            Env::new(),
            &["data", "index", "some", "none"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;

                let index = match env.get("index").map(Rc::as_ref) {
                    Some(Value::Prim(Prim::Int(n))) => usize::try_from(*n).ok(),
                    Some(Value::Prim(Prim::Uint(n))) => usize::try_from(*n).ok(),
                    _ => return Err(Diagnostic::new(expr.span, "Expected an integer index")),
                };

                let Some(element) = index.and_then(|n| elements.get(n)) else {
                    let Some(Value::Closure(none)) = env.get("none").map(Rc::as_ref) else {
                        return Err(Diagnostic::new(expr.span, "Expected an Option wrapper"));
                    };
                    let fallback = interp::apply_nullary_closure(none, expr.span)?;
                    return interp::eval(&fallback.body, fallback.applied_env);
                };

                let Some(some) = env.get("some").filter(|v| v.arity() == Some(1)) else {
                    return Err(Diagnostic::new(expr.span, "Expected an Option wrapper"));
                };

                interp::eval_unary_function(some, Rc::clone(element), expr.span)
            }),
        ),
    );
}
