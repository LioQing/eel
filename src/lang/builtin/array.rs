use std::{ops::Range, rc::Rc};

use rpds::Vector;

use super::{intrinsic, tuple};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DATA: &str = "__array_data";

pub mod literal {
    use super::*;

    // Contains spaces so user-defined names cannot shadow the literal constructor.
    pub const CTOR: &str = "array literal constructor";

    pub fn create<'src>(
        elements: Vector<Rc<Value<'src>>>,
        env: &Env<'src>,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let Some(Value::Closure(ctor)) = env.get(CTOR).map(Rc::as_ref) else {
            return Err(Diagnostic::new(span, "Array constructor unavailable"));
        };

        // The checked template `#{_}` has no free names and accepts every value.
        let tag = Value::Template(TemplateValue {
            template: Rc::new(Template {
                pattern: Spanned::new(
                    Patt::Alias(AliasPatt {
                        binder: Spanned::new(IMPLICIT_TEMPLATE_HOLE.into(), span),
                        patt: Box::new(Spanned::new(Patt::Wildcard, span)),
                    }),
                    span,
                ),
                params: vec![IMPLICIT_TEMPLATE_HOLE],
                constructible: true,
                guard: None,
            }),
            scope: TemplateScope::Captured(Env::new()),
        });
        let mut applied = interp::apply_unary_closure(ctor, Rc::new(tag), span)?;
        set_backing(&mut applied, elements);
        Ok(Value::Struct(applied))
    }
}

fn backing<'a, 'src>(value: Option<&'a Rc<Value<'src>>>) -> Option<&'a Vector<Rc<Value<'src>>>> {
    match value.map(Rc::as_ref) {
        Some(Value::Native(NativeValue::Array(elements))) => Some(elements),
        _ => None,
    }
}

fn require_backing<'a, 'src>(
    value: Option<&'a Rc<Value<'src>>>,
    span: Span,
) -> Result<&'a Vector<Rc<Value<'src>>>, Diagnostic> {
    backing(value).ok_or_else(|| Diagnostic::new(span, "Expected native Array backing"))
}

pub fn contents<'a, 'src>(
    applied: &'a Struct<'src>,
) -> Option<(&'a Value<'src>, &'a Vector<Rc<Value<'src>>>)> {
    let elements = backing(applied.applied_env.get(DATA))?;
    let Some(Value::Closure(ctor)) = applied.applied_env.get("Array").map(Rc::as_ref) else {
        return None;
    };
    let [tag] = applied.args.as_ref() else {
        return None;
    };
    (applied.ctor == ctor.definition().id).then_some((tag.value.as_ref(), elements))
}

fn set_backing<'src>(array: &mut Struct<'src>, elements: Vector<Rc<Value<'src>>>) {
    array
        .applied_env
        .insert_mut(DATA, Rc::new(Value::Native(NativeValue::Array(elements))));
}

pub fn with_slice<'src>(
    array: &Struct<'src>,
    elements: &Vector<Rc<Value<'src>>>,
    range: Range<usize>,
) -> Value<'src> {
    let mut result = array.clone();
    if range.len() != elements.len() {
        let slice = elements.iter().skip(range.start).take(range.len());
        set_backing(&mut result, slice.cloned().collect());
    }
    Value::Struct(result)
}

fn with_backing<'src>(
    result: Option<&Rc<Value<'src>>>,
    elements: Vector<Rc<Value<'src>>>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    // The bundled wrapper supplies a fresh Array(T) to preserve the constructor and tag.
    let Some(Value::Struct(result)) = result.map(Rc::as_ref) else {
        return Err(Diagnostic::new(span, "Expected a fresh Array"));
    };
    require_backing(result.applied_env.get(DATA), span)?;

    let mut result = result.clone();
    set_backing(&mut result, elements);
    Ok(Value::Struct(result))
}

/// Adds private intrinsics to the scope of the bundled std.array module only.
pub fn install(env: &mut Env<'_>) {
    env.insert_mut(
        DATA,
        Rc::new(Value::Native(NativeValue::Array(Vector::new()))),
    );
    env.insert_mut(
        "__array_is_template",
        intrinsic(
            "__array_is_template",
            Env::new(),
            &["tag"],
            Expr::Builtin(|_, env| {
                Ok(Value::Prim(Prim::Bool(matches!(
                    env.get("tag").map(Rc::as_ref),
                    Some(Value::Template(_))
                ))))
            }),
        ),
    );
    env.insert_mut(
        "__array_len",
        intrinsic(
            "__array_len",
            Env::new(),
            &["data"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                Ok(Value::Prim(Prim::Uint(elements.len() as u64)))
            }),
        ),
    );
    env.insert_mut(
        "__array_append",
        intrinsic(
            "__array_append",
            Env::new(),
            &["data", "element", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let updated = elements.push_back(Rc::clone(&env["element"]));
                with_backing(env.get("result"), updated, expr.span)
            }),
        ),
    );

    let mut pop_env = Env::new();
    if let Some(ctor) = env.get(tuple::literal::CTOR) {
        pop_env.insert_mut(tuple::literal::CTOR, Rc::clone(ctor));
    }
    env.insert_mut(
        "__array_pop",
        intrinsic(
            "__array_pop",
            pop_env,
            &["data", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                // Presence is separate from the element because unit is a valid element.
                let (present, popped, remaining) = match elements.last().zip(elements.drop_last()) {
                    Some((last, rest)) => (true, Rc::clone(last), rest),
                    None => (false, Rc::new(Value::Prim(Prim::Unit)), elements.clone()),
                };
                let rest = with_backing(env.get("result"), remaining, expr.span)?;
                tuple::literal::create(
                    Rc::new([
                        Rc::new(Value::Prim(Prim::Bool(present))),
                        popped,
                        Rc::new(rest),
                    ]),
                    env,
                    expr.span,
                )
            }),
        ),
    );
}
