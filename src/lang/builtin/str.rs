use std::rc::Rc;

use super::closure;
use crate::lang::{declare::*, diagnostic::Diagnostic};

const DATA: &str = "__str_data";

pub mod literal {
    use super::*;

    // Must contain space to avoid colliding with user-defined names.
    pub const CTOR: &str = "string literal constructor";

    pub fn patt_match(applied: &Struct<'_>, text: &str) -> bool {
        matches!(applied.applied_env.get(DATA).map(Rc::as_ref),
            Some(Value::Native(NativeValue::Str(data))) if data.as_str() == text)
    }

    pub fn set_data(applied: &mut Struct<'_>, text: Rc<String>) {
        applied
            .applied_env
            .insert_mut(DATA, Rc::new(Value::Native(NativeValue::Str(text))));
    }
}

fn backing<'a>(value: Option<&'a Value<'_>>, span: Span) -> Result<&'a str, Diagnostic> {
    match value {
        Some(Value::Native(NativeValue::Str(text))) => Ok(text.as_str()),
        _ => Err(Diagnostic::new(span, "Expected native Str backing")),
    }
}

fn native<'src>(text: String) -> Rc<Value<'src>> {
    Rc::new(Value::Native(NativeValue::Str(Rc::new(text))))
}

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

    backing(template.applied_env.get(DATA).map(Rc::as_ref), span)?;

    let mut result = template.clone();
    result.applied_env.insert_mut(DATA, native(text));

    Ok(Value::Struct(result))
}

/// Adds private intrinsics to the scope of the bundled std.str module only.
pub fn install(env: &mut Env<'_>) {
    fn intrinsic<'src>(
        name: &'static str,
        params: &[&'static str],
        body: Expr<'src>,
    ) -> Rc<Value<'src>> {
        let params = params
            .iter()
            .map(|name| Patt::Var(Binder { name, fixity: None }))
            .map(|patt| Spanned::new(patt, 0..0))
            .collect();
        Rc::new(closure(name, Env::new(), params, body))
    }

    env.insert_mut(DATA, native(String::new()));
    env.insert_mut(
        "__str_len",
        intrinsic(
            "__str_len",
            &["data"],
            Expr::Builtin(|expr, env| {
                let text = backing(env.get("data").map(Rc::as_ref), expr.span)?;
                Ok(Value::Prim(Prim::Uint(text.chars().count() as u64)))
            }),
        ),
    );
    env.insert_mut(
        "__str_append",
        intrinsic(
            "__str_append",
            &["data", "c", "template"],
            Expr::Builtin(|expr, env| {
                let Some(Value::Prim(Prim::Char(c))) = env.get("c").map(Rc::as_ref) else {
                    return Err(Diagnostic::new(expr.span, "Expected a char to append"));
                };
                let mut text = backing(env.get("data").map(Rc::as_ref), expr.span)?.to_owned();
                text.push(*c);
                with_backing(env.get("template").map(Rc::as_ref), text, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_pop",
        intrinsic(
            "__str_pop",
            &["data", "template"],
            Expr::Builtin(|expr, env| {
                let mut text = backing(env.get("data").map(Rc::as_ref), expr.span)?.to_owned();
                let popped = Value::Prim(text.pop().map_or(Prim::Unit, Prim::Char));
                let rest = with_backing(env.get("template").map(Rc::as_ref), text, expr.span)?;
                Ok(Value::Tuple(Rc::new([Rc::new(popped), Rc::new(rest)])))
            }),
        ),
    );
}
