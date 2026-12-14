use std::rc::Rc;

use super::{index_arg, intrinsic, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DATA: &str = "__tuple_data";

pub mod literal {
    use super::*;

    // Must contain space to avoid colliding with user-defined names.
    pub const CTOR: &str = "tuple literal constructor";

    pub(in crate::lang::builtin) fn scope<'src>(env: &Env<'src>) -> Env<'src> {
        let mut scope = Env::new();
        if let Some(ctor) = env.get(CTOR) {
            scope.insert_mut(CTOR, ctor.clone());
        }
        scope
    }

    pub fn create<'src>(
        elements: Rc<[ValueRef<'src>]>,
        env: &Env<'src>,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let ctor = interp::lookup_binding(env, CTOR, span)?;
        let Some(Value::Definition(Definition::Function(ctor))) = ctor.as_deref() else {
            return Err(Diagnostic::new(span, "Tuple constructor unavailable"));
        };

        let mut applied = interp::apply_nullary_closure(ctor, span)?;
        set_backing(&mut applied, elements);
        Ok(Value::Struct(applied))
    }
}

fn backing<'a, 'src>(value: Option<&'a ValueRef<'src>>) -> Option<&'a [ValueRef<'src>]> {
    match value.map(ValueRef::as_ref) {
        Some(Value::Native(NativeValue::Tuple(elements))) => Some(elements),
        _ => None,
    }
}

fn require_backing<'a, 'src>(
    value: Option<&'a ValueRef<'src>>,
    span: Span,
) -> Result<&'a [ValueRef<'src>], Diagnostic> {
    backing(value).ok_or_else(|| Diagnostic::new(span, "Expected native Tuple backing"))
}

pub fn contents<'a, 'src>(applied: &'a Struct<'src>) -> Option<&'a [ValueRef<'src>]> {
    let elements = backing(applied.applied_env.get(DATA))?;
    let Some(Value::Definition(Definition::Function(ctor))) =
        applied.applied_env.get("Tuple").map(ValueRef::as_ref)
    else {
        return None;
    };
    (applied.ctor == ctor.definition().id).then_some(elements)
}

fn native<'src>(elements: Rc<[ValueRef<'src>]>) -> ValueRef<'src> {
    ValueRef::new(Value::Native(NativeValue::Tuple(elements)))
}

fn set_backing<'src>(applied: &mut Struct<'src>, elements: Rc<[ValueRef<'src>]>) {
    applied.applied_env.insert_mut(DATA, native(elements));
}

/// Adds private intrinsics to the scope of the bundled std.tuple module only.
pub fn install(env: &mut Env<'_>) {
    env.insert_mut(DATA, native(Rc::default()));
    env.insert_mut(
        "__tuple_same_len",
        intrinsic(
            "__tuple_same_len",
            Env::new(),
            &["data", "other"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let other = match env["other"].as_ref() {
                    Value::Struct(other) => contents(other),
                    _ => None,
                }
                .ok_or_else(|| Diagnostic::new(expr.span, "Expected a Tuple"))?;
                Ok(Value::Prim(Prim::Bool(elements.len() == other.len())))
            }),
        ),
    );
    env.insert_mut(
        "__tuple_get",
        intrinsic(
            "__tuple_get",
            Env::new(),
            &["data", "index", "some", "none"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let index = index_arg(env, expr.span)?;
                wrap_option(index.and_then(|n| elements.get(n)).cloned(), env, expr.span)
            }),
        ),
    );
}
