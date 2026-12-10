use std::rc::Rc;

use super::{intrinsic, tuple};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DATA: &str = "__str_data";

pub mod literal {
    use super::*;

    // Must contain space to avoid colliding with user-defined names.
    pub const CTOR: &str = "string literal constructor";

    pub fn create<'src>(
        text: Rc<String>,
        env: &Env<'src>,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let Some(Value::Closure(ctor)) = env.get(CTOR).map(Rc::as_ref) else {
            // Core bundled scopes (such as std.opt) load before std.str.
            // Preserve literal text there for diagnostics without importing Str.
            return Ok(Value::Native(NativeValue::Str(text)));
        };

        let mut applied = interp::apply_nullary_closure(ctor, span)?;
        set_backing(&mut applied, text);
        Ok(Value::Struct(applied))
    }
}

fn backing<'a>(value: Option<&'a Rc<Value<'_>>>) -> Option<&'a str> {
    match value.map(Rc::as_ref) {
        Some(Value::Native(NativeValue::Str(text))) => Some(text.as_str()),
        _ => None,
    }
}

fn require_backing<'a>(
    value: Option<&'a Rc<Value<'_>>>,
    span: Span,
) -> Result<&'a str, Diagnostic> {
    backing(value).ok_or_else(|| Diagnostic::new(span, "Expected native Str backing"))
}

pub fn contents<'a>(applied: &'a Struct<'_>) -> Option<&'a str> {
    let text = backing(applied.applied_env.get(DATA))?;
    let Some(Value::Closure(ctor)) = applied.applied_env.get("Str").map(Rc::as_ref) else {
        return None;
    };
    (applied.ctor == ctor.definition().id).then_some(text)
}

fn native<'src>(text: Rc<String>) -> Rc<Value<'src>> {
    Rc::new(Value::Native(NativeValue::Str(text)))
}

fn set_backing(applied: &mut Struct<'_>, text: Rc<String>) {
    applied.applied_env.insert_mut(DATA, native(text));
}

/// Adds private intrinsics to the scope of the bundled std.str module only.
pub fn install(env: &mut Env<'_>) {
    // The bundled wrapper supplies a fresh Str() so the result has the same
    // constructor and fields. Its captured backing is not an argument or a field.
    fn with_backing<'src>(
        template: Option<&Value<'src>>,
        text: String,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let Some(Value::Struct(template)) = template else {
            return Err(Diagnostic::new(span, "Expected a Str template"));
        };

        require_backing(template.applied_env.get(DATA), span)?;

        let mut result = template.clone();
        set_backing(&mut result, Rc::new(text));

        Ok(Value::Struct(result))
    }

    env.insert_mut(DATA, native(Rc::default()));
    env.insert_mut(
        "__str_len",
        intrinsic(
            "__str_len",
            Env::new(),
            &["data"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                Ok(Value::Prim(Prim::Uint(text.chars().count() as u64)))
            }),
        ),
    );
    env.insert_mut(
        "__str_append",
        intrinsic(
            "__str_append",
            Env::new(),
            &["data", "c", "template"],
            Expr::Builtin(|expr, env| {
                let Some(Value::Prim(Prim::Char(c))) = env.get("c").map(Rc::as_ref) else {
                    return Err(Diagnostic::new(expr.span, "Expected a char to append"));
                };
                let mut text = require_backing(env.get("data"), expr.span)?.to_owned();
                text.push(*c);
                with_backing(env.get("template").map(Rc::as_ref), text, expr.span)
            }),
        ),
    );

    let mut pop_env = Env::new();
    if let Some(ctor) = env.get(tuple::literal::CTOR) {
        pop_env.insert_mut(tuple::literal::CTOR, Rc::clone(ctor));
    }
    env.insert_mut(
        "__str_pop",
        intrinsic(
            "__str_pop",
            pop_env,
            &["data", "template"],
            Expr::Builtin(|expr, env| {
                let mut text = require_backing(env.get("data"), expr.span)?.to_owned();
                let popped = Value::Prim(text.pop().map_or(Prim::Unit, Prim::Char));
                let rest = with_backing(env.get("template").map(Rc::as_ref), text, expr.span)?;
                tuple::literal::create(Rc::new([Rc::new(popped), Rc::new(rest)]), env, expr.span)
            }),
        ),
    );
}
