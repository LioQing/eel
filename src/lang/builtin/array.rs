use std::{alloc::Layout, ops::Range, rc::Rc};

use rpds::Vector;

use super::{count_arg, flag, index_arg, integer_arg, intrinsic, tuple, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DATA: &str = "__array_data";

pub mod literal {
    use super::*;

    // Contains spaces so user-defined names cannot shadow the literal constructor.
    pub const CTOR: &str = "array literal constructor";

    pub fn create<'src>(
        elements: Vector<ValueRef<'src>>,
        env: &Env<'src>,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let ctor = interp::lookup_binding(env, CTOR, span)?;
        let Some(Value::Definition(Definition::Function(ctor))) = ctor.as_deref() else {
            return Err(Diagnostic::new(span, "Array constructor unavailable"));
        };

        let mut applied = interp::apply_nullary_closure(ctor, span)?;
        set_backing(&mut applied, elements);
        Ok(Value::Struct(applied))
    }
}

fn backing<'a, 'src>(value: Option<&'a ValueRef<'src>>) -> Option<&'a Vector<ValueRef<'src>>> {
    match value.map(ValueRef::as_ref) {
        Some(Value::Native(NativeValue::Array(elements))) => Some(elements),
        _ => None,
    }
}

fn require_backing<'a, 'src>(
    value: Option<&'a ValueRef<'src>>,
    span: Span,
) -> Result<&'a Vector<ValueRef<'src>>, Diagnostic> {
    backing(value).ok_or_else(|| Diagnostic::new(span, "Expected native Array backing"))
}

pub fn contents<'a, 'src>(applied: &'a Struct<'src>) -> Option<&'a Vector<ValueRef<'src>>> {
    let elements = backing(applied.applied_env.get(DATA))?;
    let Some(Value::Definition(Definition::Function(ctor))) =
        applied.applied_env.get("Array").map(ValueRef::as_ref)
    else {
        return None;
    };
    (applied.ctor == ctor.definition().id).then_some(elements)
}

fn set_backing<'src>(array: &mut Struct<'src>, elements: Vector<ValueRef<'src>>) {
    array.applied_env.insert_mut(
        DATA,
        ValueRef::new(Value::Native(NativeValue::Array(elements))),
    );
}

fn slice<'src>(elements: &Vector<ValueRef<'src>>, range: Range<usize>) -> Vector<ValueRef<'src>> {
    if range.len() == elements.len() {
        elements.clone()
    } else {
        elements
            .iter()
            .skip(range.start)
            .take(range.len())
            .cloned()
            .collect()
    }
}

pub fn with_slice<'src>(
    array: &Struct<'src>,
    elements: &Vector<ValueRef<'src>>,
    range: Range<usize>,
) -> Value<'src> {
    let mut result = array.clone();
    if range.len() != elements.len() {
        set_backing(&mut result, slice(elements, range));
    }
    Value::Struct(result)
}

pub(super) fn with_backing<'src>(
    result: Option<&ValueRef<'src>>,
    elements: Vector<ValueRef<'src>>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    // The bundled wrapper supplies a fresh Array() to preserve the constructor.
    let Some(Value::Struct(result)) = result.map(ValueRef::as_ref) else {
        return Err(Diagnostic::new(span, "Expected a fresh Array"));
    };
    require_backing(result.applied_env.get(DATA), span)?;

    let mut result = result.clone();
    set_backing(&mut result, elements);
    Ok(Value::Struct(result))
}

// A fallible merge can stop immediately on an Eel diagnostic. Rust's sort_by
// needs an infallible total order, which user callbacks cannot guarantee.
fn sort<'src>(env: &Env<'src>, span: Span) -> Result<Value<'src>, Diagnostic> {
    let elements = require_backing(env.get("data"), span)?;
    let default = flag(env, "default");
    let greater = |a: &ValueRef<'src>, b: &ValueRef<'src>| {
        if default {
            match (a.as_ref(), b.as_ref()) {
                (Value::Prim(x), Value::Prim(y)) => {
                    if let Some(order) = super::prim::compare(x, y) {
                        return Ok(order.is_gt());
                    }
                }
                (Value::Struct(x), Value::Struct(y)) => {
                    if let (Some(x), Some(y)) = (super::str::contents(x), super::str::contents(y)) {
                        return Ok(x > y);
                    }
                }
                _ => {}
            }
        }
        let args = tuple::literal::create(Rc::new([a.clone(), b.clone()]), env, span)?;
        match interp::eval_unary_function(&env["greater"], ValueRef::new(args), span)? {
            Value::Prim(Prim::Bool(result)) => Ok(result),
            _ => Err(Diagnostic::new(
                span,
                "Expected a boolean ordering predicate",
            )),
        }
    };
    let mut items: Vec<_> = elements.iter().cloned().collect();
    let mut buffer = Vec::with_capacity(items.len());
    let mut width = 1;
    while width < items.len() {
        for run in items.chunks(width * 2) {
            let (mut left, mut right) = run.split_at(width.min(run.len()));
            while let (Some(a), Some(b)) = (left.first(), right.first()) {
                if greater(a, b)? {
                    buffer.push(b.clone());
                    right = &right[1..];
                } else {
                    buffer.push(a.clone());
                    left = &left[1..];
                }
            }
            buffer.extend_from_slice(left);
            buffer.extend_from_slice(right);
        }
        std::mem::swap(&mut items, &mut buffer);
        buffer.clear();
        width *= 2;
    }
    with_backing(env.get("result"), items.into_iter().collect(), span)
}

/// Adds private intrinsics to the scope of the bundled std.array module only.
pub fn install(env: &mut Env<'_>) {
    super::iter::install_source(env);
    env.insert_mut(
        "__array_collect",
        intrinsic(
            "__array_collect",
            Env::new(),
            &["cursor", "advance", "result"],
            Expr::Iter(super::iter::Terminal::Array),
        ),
    );
    env.insert_mut(
        "__array_sort",
        intrinsic(
            "__array_sort",
            tuple::literal::scope(env),
            &["data", "default", "greater", "result"],
            Expr::Builtin(|expr, env| sort(env, expr.span)),
        ),
    );
    env.insert_mut(
        DATA,
        ValueRef::new(Value::Native(NativeValue::Array(Vector::new()))),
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
        "__array_is_empty",
        intrinsic(
            "__array_is_empty",
            Env::new(),
            &["data"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                Ok(Value::Prim(Prim::Bool(elements.is_empty())))
            }),
        ),
    );
    env.insert_mut(
        "__array_concat",
        intrinsic(
            "__array_concat",
            Env::new(),
            &["data", "other", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let other = match env["other"].as_ref() {
                    Value::Struct(other) => contents(other),
                    _ => None,
                }
                .ok_or_else(|| Diagnostic::new(expr.span, "Expected an Array"))?;
                let updated = if elements.is_empty() {
                    other.clone()
                } else {
                    let mut updated = elements.clone();
                    updated.extend(other.iter().cloned());
                    updated
                };
                with_backing(env.get("result"), updated, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__array_repeat",
        intrinsic(
            "__array_repeat",
            Env::new(),
            &["data", "count", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let count = count_arg(env, expr.span)?;
                let repeated = if count == 0 || elements.is_empty() {
                    Vector::new()
                } else if count == 1 {
                    elements.clone()
                } else {
                    // Check the size of the element pointers before building the vector.
                    elements
                        .len()
                        .checked_mul(count)
                        .and_then(|len| Layout::array::<ValueRef<'_>>(len).ok())
                        .ok_or_else(|| Diagnostic::new(expr.span, "Repeated array is too large"))?;
                    let mut repeated = elements.clone();
                    repeated.extend((1..count).flat_map(|_| elements.iter().cloned()));
                    repeated
                };
                with_backing(env.get("result"), repeated, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__array_push",
        intrinsic(
            "__array_push",
            Env::new(),
            &["data", "element", "front", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let element = env["element"].clone();
                let updated = if flag(env, "front") {
                    std::iter::once(element)
                        .chain(elements.iter().cloned())
                        .collect()
                } else {
                    elements.push_back(element)
                };
                with_backing(env.get("result"), updated, expr.span)
            }),
        ),
    );

    env.insert_mut(
        "__array_split",
        intrinsic(
            "__array_split",
            tuple::literal::scope(env),
            &["data", "front", "result", "some", "none"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let front = flag(env, "front");
                let split = if front {
                    elements
                        .first()
                        .map(|first| (first, slice(elements, 1..elements.len())))
                } else {
                    elements.last().zip(elements.drop_last())
                };
                let Some((edge, remaining)) = split else {
                    return wrap_option(None, env, expr.span);
                };
                let rest = ValueRef::new(with_backing(env.get("result"), remaining, expr.span)?);
                let edge = edge.clone();
                let pair = if front { [edge, rest] } else { [rest, edge] };
                let pair = tuple::literal::create(Rc::new(pair), env, expr.span)?;
                wrap_option(Some(ValueRef::new(pair)), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__array_set",
        intrinsic(
            "__array_set",
            Env::new(),
            &["data", "index", "element", "result", "some", "none"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let updated = index_arg(env, expr.span)?
                    .and_then(|i| elements.set(i, env["element"].clone()))
                    .map(|xs| with_backing(env.get("result"), xs, expr.span).map(ValueRef::new))
                    .transpose()?;
                wrap_option(updated, env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__array_reverse",
        intrinsic(
            "__array_reverse",
            Env::new(),
            &["data", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                with_backing(
                    env.get("result"),
                    elements.iter().rev().cloned().collect(),
                    expr.span,
                )
            }),
        ),
    );
    env.insert_mut(
        "__array_get",
        intrinsic(
            "__array_get",
            Env::new(),
            &["data", "index", "some", "none"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let index = index_arg(env, expr.span)?;
                wrap_option(index.and_then(|n| elements.get(n)).cloned(), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__array_last",
        intrinsic(
            "__array_last",
            Env::new(),
            &["data", "some", "none"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                wrap_option(elements.last().cloned(), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__array_slice",
        intrinsic(
            "__array_slice",
            Env::new(),
            &["data", "start", "end", "result"],
            Expr::Builtin(|expr, env| {
                let elements = require_backing(env.get("data"), expr.span)?;
                let limit = elements.len() as i128;
                let start = integer_arg(env.get("start"), expr.span)?.clamp(0, limit);
                let end = integer_arg(env.get("end"), expr.span)?.clamp(start, limit);
                let range = start as usize..end as usize;
                with_backing(env.get("result"), slice(elements, range), expr.span)
            }),
        ),
    );
}
