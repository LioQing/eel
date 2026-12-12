use std::{cmp::Ordering, mem::discriminant, rc::Rc};

use super::{closure, str, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic};

// Unspellable bindings for standard library types returned by primitive methods.
pub const STR_CTOR: &str = "primitive Str constructor";
pub const OPTION_SOME: &str = "primitive Option some";
pub const OPTION_NONE: &str = "primitive Option none";

fn primitive_eq(a: &Prim, b: &Value<'_>) -> Option<bool> {
    match b {
        Value::Prim(b) if discriminant(a) == discriminant(b) => Some(a == b),
        _ => None,
    }
}

fn primitive_ordered_cmp(
    a: &Prim,
    b: &Value<'_>,
    test: impl FnOnce(Ordering) -> bool,
) -> Option<bool> {
    use Prim::{Char, Float, Int, Uint};

    let Value::Prim(b) = b else {
        return None;
    };

    let order = match (a, b) {
        (Int(a), Int(b)) => Some(a.cmp(b)),
        (Uint(a), Uint(b)) => Some(a.cmp(b)),
        (Float(a), Float(b)) => a.partial_cmp(b),
        (Char(a), Char(b)) => Some(a.cmp(b)),
        _ => return None,
    };

    // NaN is unordered, so all four ordering comparisons return false.
    Some(order.is_some_and(test))
}

fn primitive_conversion(value: &Prim, target: PrimType) -> Result<Prim, &'static str> {
    use Prim::{Char, Float, Int, Uint};
    use PrimType as Type;

    const INT_LIMIT: f64 = 9_223_372_036_854_775_808.0; // 2^63
    const UINT_LIMIT: f64 = 18_446_744_073_709_551_616.0; // 2^64

    fn truncate(value: f64, range: std::ops::Range<f64>) -> Result<f64, &'static str> {
        if !value.is_finite() {
            return Err("value is not finite");
        }
        let value = value.trunc();

        range
            .contains(&value)
            .then_some(value)
            .ok_or("value is out of range")
    }

    fn code_point(value: impl TryInto<u32>) -> Result<Prim, &'static str> {
        value
            .try_into()
            .ok()
            .and_then(char::from_u32)
            .map(Char)
            .ok_or("value is not a Unicode scalar value")
    }

    Ok(match (value, target) {
        (Int(value), Type::Float) => Float(*value as f64),
        (Uint(value), Type::Float) => Float(*value as f64),
        (Char(value), Type::Float) => Float(f64::from(u32::from(*value))),
        (Float(value), Type::Int) => Int(truncate(*value, -INT_LIMIT..INT_LIMIT)? as i64),
        (Uint(value), Type::Int) => {
            Int(i64::try_from(*value).map_err(|_| "value is out of range")?)
        }
        (Char(value), Type::Int) => Int(i64::from(u32::from(*value))),
        (Float(value), Type::Uint) => Uint(truncate(*value, 0.0..UINT_LIMIT)? as u64),
        (Int(value), Type::Uint) => {
            Uint(u64::try_from(*value).map_err(|_| "value is out of range")?)
        }
        (Char(value), Type::Uint) => Uint(u64::from(u32::from(*value))),
        (Float(value), Type::Char) => {
            let limit = f64::from(u32::from(char::MAX) + 1);
            code_point(truncate(*value, 0.0..limit)? as u32)?
        }
        (Int(value), Type::Char) => code_point(*value)?,
        (Uint(value), Type::Char) => code_point(*value)?,
        _ if value.prim_type() == target => value.clone(),
        _ => return Err("conversion is not supported"),
    })
}

pub fn eval_primitive_field<'src>(
    receiver: Prim,
    field: Spanned<&str>,
    scope: &Env<'src>,
) -> Result<Value<'src>, Diagnostic> {
    use Prim::{Bool, Char, Float, Int, Uint};

    const RECEIVER: &str = "self";

    fn convert<'src>(
        span: Span,
        receiver: &Prim,
        target: PrimType,
    ) -> Result<Value<'src>, Diagnostic> {
        primitive_conversion(receiver, target)
            .map(Value::Prim)
            .map_err(|reason| {
                Diagnostic::new(
                    span,
                    format!(
                        "Cannot convert `{receiver}` from {} to {target}: {reason}",
                        receiver.prim_type()
                    ),
                )
            })
    }

    macro_rules! method {
        ($name:literal [$span:ident, $a:ident $(, $arg:ident)*] => $body:expr) => {
            method!($name [$span, $a $(, $arg)*] [env] => $body)
        };
        ($name:literal [$span:ident, $a:ident $(, $arg:ident)*] [$env:ident] => $body:expr) => {
            (
                $name,
                vec![$(stringify!($arg).into()),*],
                Expr::Builtin(|expr, $env| {
                    let $span = expr.span;
                    let Value::Prim($a) = $env[RECEIVER].as_ref() else {
                        unreachable!("Primitive method must have a captured receiver");
                    };
                    $(let $arg = $env[stringify!($arg)].as_ref();)*
                    $body
                }),
            )
        };
    }

    macro_rules! bitwise {
        ($name:literal, $op:tt) => {
            method!($name [span, a, b] => {
                match (a, b) {
                    (Int(a), Value::Prim(Int(b))) => Ok(Value::Prim(Int(*a $op *b))),
                    (Uint(a), Value::Prim(Uint(b))) => Ok(Value::Prim(Uint(*a $op *b))),
                    (Bool(a), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a $op *b))),
                    _ => Err(Diagnostic::new(
                        span,
                        format!("Expected two integers of the same type or two booleans for `{}`, but got {a} and {b}", stringify!($op)),
                    )),
                }
            })
        };
    }

    macro_rules! shift {
        ($name:literal, $op:tt) => {
            method!($name [span, a, b] => {
                let type_error = || Diagnostic::new(
                    span,
                    format!("Expected integer operands for `{}`, but got {a} and {b}", stringify!($op)),
                );
                let count = match b {
                    Value::Prim(Int(count)) => u32::try_from(*count).ok(),
                    Value::Prim(Uint(count)) => u32::try_from(*count).ok(),
                    _ => return Err(type_error()),
                }
                .filter(|count| *count < u64::BITS)
                .ok_or_else(|| Diagnostic::new(
                    span,
                    format!("Expected shift count for `{}` to be in 0..=63, but got {b}", stringify!($op)),
                ))?;
                match a {
                    Int(a) => Ok(Value::Prim(Int(*a $op count))),
                    Uint(a) => Ok(Value::Prim(Uint(*a $op count))),
                    _ => Err(type_error()),
                }
            })
        };
    }

    macro_rules! ordered {
        ($name:literal, $test:ident, $comparison:literal) => {
            method!($name [span, a, b] => {
                primitive_ordered_cmp(a, b, Ordering::$test)
                    .map(|result| Value::Prim(Bool(result)))
                    .ok_or_else(|| Diagnostic::new(
                        span,
                        format!("Cannot compare {a} and {b} for {}", $comparison),
                    ))
            })
        };
    }

    let mut env = Env::new();
    let mut capture = |bindings: &[(&str, &'static str)]| {
        for &(key, name) in bindings {
            if let Some(value) = scope.get(key) {
                env.insert_mut(name, Rc::clone(value));
            }
        }
    };

    macro_rules! option_method {
        ($name:literal [$span:ident, $a:ident, $b:ident] => $body:expr) => {{
            capture(&[(OPTION_SOME, "some"), (OPTION_NONE, "none")]);
            method!($name [$span, $a, $b] [env] => {
                let value: Option<Prim> = $body;
                wrap_option(value.map(|v| Rc::new(Value::Prim(v))), env, $span)
            })
        }};
    }

    macro_rules! checked {
        ($name:literal, $op:ident) => {
            option_method!($name [span, a, b] => match (a, b) {
                (Int(a), Value::Prim(Int(b))) => a.$op(*b).map(Int),
                (Uint(a), Value::Prim(Uint(b))) => a.$op(*b).map(Uint),
                _ => return Err(Diagnostic::new(
                    span,
                    concat!("Expected two integers of the same type for `", $name, "`"),
                )),
            })
        };
    }

    macro_rules! unary {
        ($name:literal, $input:ident, $output:ident, $op:ident) => {
            method!($name [span, a] => match a {
                $input(a) => Ok(Value::Prim($output(a.$op()))),
                _ => Err(Diagnostic::new(span, concat!("Invalid receiver for `", $name, "`"))),
            })
        };
    }

    macro_rules! extremum {
        ($name:literal, $op:ident) => {
            method!($name [span, a, b] => match (a, b) {
                (Int(a), Value::Prim(Int(b))) => Ok(Value::Prim(Int((*a).$op(*b)))),
                (Uint(a), Value::Prim(Uint(b))) => Ok(Value::Prim(Uint((*a).$op(*b)))),
                (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a.$op(*b)))),
                _ => Err(Diagnostic::new(
                    span,
                    concat!("Expected two numbers of the same type for `", $name, "`"),
                )),
            })
        };
    }

    let (name, params, body) = match field.value {
        "to_float" => method!("to_float" [span, a] => convert(span, a, PrimType::Float)),
        "to_int" => method!("to_int" [span, a] => convert(span, a, PrimType::Int)),
        "to_uint" => method!("to_uint" [span, a] => convert(span, a, PrimType::Uint)),
        "to_char" => method!("to_char" [span, a] => convert(span, a, PrimType::Char)),
        "to_str" => {
            capture(&[(STR_CTOR, str::literal::CTOR)]);
            method!("to_str" [span, a] [env] => {
                let text = match a {
                    Uint(a) => a.to_string(),
                    Char(a) => a.to_string(),
                    _ => a.to_string(),
                };
                str::literal::create(Rc::new(text), env, span)
            })
        }
        "abs" => method!("abs" [span, a] => match a {
            Int(a) => a.checked_abs()
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a}.abs()"))),
            Float(a) => Ok(Value::Prim(Float(a.abs()))),
            _ => Err(Diagnostic::new(span, "Expected an int or float for `abs`")),
        }),
        "signum" => method!("signum" [span, a] => match a {
            Int(a) => Ok(Value::Prim(Int(a.signum()))),
            Float(a) => Ok(Value::Prim(Float(a.signum()))),
            _ => Err(Diagnostic::new(span, "Expected an int or float for `signum`")),
        }),
        "rem_euclid" => method!("rem_euclid" [span, a, divisor] => match (a, divisor) {
            (Int(_), Value::Prim(Int(0))) => Err(Diagnostic::new(span, "Zero divisor for `rem_euclid`")),
            (Int(a), Value::Prim(Int(b))) => a.checked_rem_euclid(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a}.rem_euclid({b})"))),
            _ => Err(Diagnostic::new(span, "Expected two int values for `rem_euclid`")),
        }),
        "checked_add" => checked!("checked_add", checked_add),
        "checked_sub" => checked!("checked_sub", checked_sub),
        "checked_mul" => checked!("checked_mul", checked_mul),
        "checked_div" => checked!("checked_div", checked_div),
        "floor" => unary!("floor", Float, Float, floor),
        "ceil" => unary!("ceil", Float, Float, ceil),
        "round" => unary!("round", Float, Float, round),
        "sqrt" => unary!("sqrt", Float, Float, sqrt),
        "is_finite" => unary!("is_finite", Float, Bool, is_finite),
        "is_nan" => unary!("is_nan", Float, Bool, is_nan),
        "is_whitespace" => unary!("is_whitespace", Char, Bool, is_whitespace),
        "is_alphabetic" => unary!("is_alphabetic", Char, Bool, is_alphabetic),
        "is_ascii_digit" => unary!("is_ascii_digit", Char, Bool, is_ascii_digit),
        "to_digit" => option_method!("to_digit" [span, a, radix] => {
            let Char(a) = a else {
                return Err(Diagnostic::new(span, "Expected a char for `to_digit`"));
            };
            let radix = match radix {
                Value::Prim(Int(radix)) => i128::from(*radix),
                Value::Prim(Uint(radix)) => i128::from(*radix),
                _ => return Err(Diagnostic::new(span, "Expected an integer radix for `to_digit`")),
            };
            if !(2..=36).contains(&radix) {
                return Err(Diagnostic::new(span, "Expected radix for `to_digit` to be in 2..=36"));
            }
            a.to_digit(radix as u32).map(|value| Uint(u64::from(value)))
        }),
        "min" => extremum!("min", min),
        "max" => extremum!("max", max),
        "clamp" => method!("clamp" [span, a, min, max] => {
            let invalid_bounds = || Diagnostic::new(span, "Expected `clamp` bounds to satisfy min <= max");
            Ok(Value::Prim(match (a, min, max) {
                (Int(a), Value::Prim(Int(min)), Value::Prim(Int(max))) => {
                    if min > max {
                        return Err(invalid_bounds());
                    }
                    Int((*a).clamp(*min, *max))
                }
                (Uint(a), Value::Prim(Uint(min)), Value::Prim(Uint(max))) => {
                    if min > max {
                        return Err(invalid_bounds());
                    }
                    Uint((*a).clamp(*min, *max))
                }
                (Float(a), Value::Prim(Float(min)), Value::Prim(Float(max))) => {
                    if min.is_nan() || max.is_nan() || min > max {
                        return Err(invalid_bounds());
                    }
                    Float(a.clamp(*min, *max))
                }
                _ => return Err(Diagnostic::new(span, "Expected three numbers of the same type for `clamp`")),
            }))
        }),
        "add" => method!("add" [span, a, b] => match (a, b) {
            (Int(a), Value::Prim(Int(b))) => a.checked_add(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} + {b}"))),
            (Uint(a), Value::Prim(Uint(b))) => a.checked_add(*b)
                .map(|value| Value::Prim(Uint(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Unsigned integer overflow: {a}u + {b}u"))),
            (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a + b))),
            _ => Err(Diagnostic::new(span, format!("Cannot add {a} and {b}"))),
        }),
        "sub" => method!("sub" [span, a, b] => match (a, b) {
            (Int(a), Value::Prim(Int(b))) => a.checked_sub(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} - {b}"))),
            (Uint(a), Value::Prim(Uint(b))) => a.checked_sub(*b)
                .map(|value| Value::Prim(Uint(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Unsigned integer underflow: {a}u - {b}u"))),
            (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a - b))),
            _ => Err(Diagnostic::new(span, format!("Cannot subtract {b} from {a}"))),
        }),
        "mul" => method!("mul" [span, a, b] => match (a, b) {
            (Int(a), Value::Prim(Int(b))) => a.checked_mul(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} * {b}"))),
            (Uint(a), Value::Prim(Uint(b))) => a.checked_mul(*b)
                .map(|value| Value::Prim(Uint(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Unsigned integer overflow: {a}u * {b}u"))),
            (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a * b))),
            _ => Err(Diagnostic::new(span, format!("Cannot multiply {a} and {b}"))),
        }),
        "div" => method!("div" [span, a, b] => match (a, b) {
            (Int(a), Value::Prim(Int(b))) if *b != 0 => a.checked_div(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} / {b}"))),
            (Uint(a), Value::Prim(Uint(b))) if *b != 0 => Ok(Value::Prim(Uint(a / b))),
            (Float(a), Value::Prim(Float(b))) if *b != 0.0 => Ok(Value::Prim(Float(a / b))),
            _ => Err(Diagnostic::new(span, format!("Cannot divide {a} by {b}"))),
        }),
        "mod" => method!("mod" [span, a, b] => match (a, b) {
            (Int(a), Value::Prim(Int(b))) if *b != 0 => a.checked_rem(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} % {b}"))),
            (Uint(a), Value::Prim(Uint(b))) if *b != 0 => Ok(Value::Prim(Uint(a % b))),
            _ => Err(Diagnostic::new(span, format!("Cannot modulo {a} by {b}"))),
        }),
        "bit_and" => bitwise!("bit_and", &),
        "bit_or" => bitwise!("bit_or", |),
        "bit_xor" => bitwise!("bit_xor", ^),
        "shl" => shift!("shl", <<),
        "shr" => shift!("shr", >>),
        "eq" => method!("eq" [span, a, b] => {
            primitive_eq(a, b)
                .map(|equal| Value::Prim(Bool(equal)))
                .ok_or_else(|| Diagnostic::new(span, format!("Cannot compare {a} and {b} for equality")))
        }),
        "ne" => method!("ne" [span, a, b] => {
            primitive_eq(a, b)
                .map(|equal| Value::Prim(Bool(!equal)))
                .ok_or_else(|| Diagnostic::new(span, format!("Cannot compare {a} and {b} for inequality")))
        }),
        "gt" => ordered!("gt", is_gt, "greater than"),
        "lt" => ordered!("lt", is_lt, "less than"),
        "ge" => ordered!("ge", is_ge, "greater than or equal"),
        "le" => ordered!("le", is_le, "less than or equal"),
        "and" => method!("and" [span, a, b] => match (a, b) {
            (Bool(a), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a && *b))),
            _ => Err(Diagnostic::new(span, format!("Expected booleans for `&&`, but got {a} and {b}"))),
        }),
        "or" => method!("or" [span, a, b] => match (a, b) {
            (Bool(a), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a || *b))),
            _ => Err(Diagnostic::new(span, format!("Expected booleans for `||`, but got {a} and {b}"))),
        }),
        "not" => method!("not" [span, value] => match value {
            Bool(value) => Ok(Value::Prim(Bool(!value))),
            _ => Err(Diagnostic::new(span, format!("Expected a boolean for `not`, but got {value}"))),
        }),
        "complement" => method!("complement" [span, value] => match value {
            Int(value) => Ok(Value::Prim(Int(!value))),
            Uint(value) => Ok(Value::Prim(Uint(!value))),
            Bool(value) => Ok(Value::Prim(Bool(!value))),
            _ => Err(Diagnostic::new(span, format!("Expected an integer or boolean for `complement`, but got {value}"))),
        }),
        name => {
            return Err(Diagnostic::new(
                field.span,
                format!(
                    "Primitive type `{}` has no field `{name}`",
                    receiver.prim_type()
                ),
            ));
        }
    };

    env.insert_mut(RECEIVER, Rc::new(Value::Prim(receiver)));
    Ok(closure(name, env, params, body))
}

pub fn install(env: &mut Env<'_>) {
    for ty in [
        PrimType::Unit,
        PrimType::Float,
        PrimType::Int,
        PrimType::Uint,
        PrimType::Char,
        PrimType::Bool,
    ] {
        env.insert_mut(ty.constructor_name(), Rc::new(Value::PrimCtor(ty)));
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lang::{
        builtin::tests::{binding, call, evaluate, function, op, spanned, var},
        interp::eval,
        tests::ops_env,
    };

    fn applications<'src>(
        name: &'src str,
        a: Value<'src>,
        b: Value<'src>,
    ) -> [(Spanned<Expr<'src>>, Span); 2] {
        let infix_span = (10..10 + name.len()).into();
        let prefix_span = (0..name.len()).into();
        let args = vec![spanned(Expr::Lit(a)), spanned(Expr::Lit(b))];
        let infix = spanned(op(
            args[0].clone(),
            Spanned::new(Expr::Var(name), infix_span),
            args[1].clone(),
        ));
        let prefix = evaluate(call(Spanned::new(Expr::Var(name), prefix_span), args));
        [(infix, infix_span), (prefix, prefix_span)]
    }

    #[test]
    fn test_integer_arithmetic_boundaries() {
        for (a, op, b, expected) in [
            (i64::MAX, "+", 0, i64::MAX),
            (i64::MIN, "+", 0, i64::MIN),
            (i64::MAX, "+", i64::MIN, -1),
            (i64::MAX, "+", -1, i64::MAX - 1),
            (i64::MIN, "+", 1, i64::MIN + 1),
            (i64::MAX, "-", 0, i64::MAX),
            (i64::MIN, "-", 0, i64::MIN),
            (-1, "-", i64::MAX, i64::MIN),
            (i64::MIN, "-", -1, i64::MIN + 1),
            (i64::MAX, "-", i64::MAX, 0),
            (i64::MAX, "*", 1, i64::MAX),
            (i64::MIN, "*", 1, i64::MIN),
            (i64::MAX, "*", 0, 0),
            (i64::MIN, "*", 0, 0),
            (i64::MAX, "*", -1, -i64::MAX),
            (i64::MIN, "/", 1, i64::MIN),
            (i64::MAX, "/", -1, -i64::MAX),
            (i64::MIN, "/", i64::MIN, 1),
            (0, "/", -1, 0),
            (7, "/", -3, -2),
            (-7, "/", 3, -2),
            (-7, "/", -3, 2),
            (i64::MIN, "%", 1, 0),
            (i64::MIN, "%", i64::MIN, 0),
            (i64::MAX, "%", -1, 0),
            (0, "%", -1, 0),
            (-7, "%", 3, -1),
            (7, "%", -3, 1),
        ] {
            for (expr, _) in applications(op, Value::Prim(Prim::Int(a)), Value::Prim(Prim::Int(b)))
            {
                assert_eq!(
                    eval(&expr, ops_env()),
                    Ok(Value::Prim(Prim::Int(expected))),
                    "{a} {op} {b}"
                );
            }
        }
    }

    #[test]
    fn test_integer_arithmetic_overflow() {
        for (a, op, b) in [
            (i64::MAX, "+", 1),
            (1, "+", i64::MAX),
            (i64::MIN, "+", -1),
            (-1, "+", i64::MIN),
            (i64::MAX, "+", i64::MAX),
            (i64::MIN, "+", i64::MIN),
            (i64::MIN, "-", 1),
            (i64::MAX, "-", -1),
            (0, "-", i64::MIN),
            (i64::MAX, "-", i64::MIN),
            (i64::MAX, "*", 2),
            (2, "*", i64::MAX),
            (i64::MIN, "*", 2),
            (i64::MIN, "*", -1),
            (-1, "*", i64::MIN),
            (i64::MIN, "*", i64::MIN),
            (i64::MIN, "/", -1),
            (i64::MIN, "%", -1),
        ] {
            for (expr, span) in
                applications(op, Value::Prim(Prim::Int(a)), Value::Prim(Prim::Int(b)))
            {
                assert_eq!(
                    eval(&expr, ops_env()),
                    Err(Diagnostic::new(
                        span,
                        format!("Integer overflow: {a} {op} {b}")
                    )),
                    "{a} {op} {b}",
                );
            }
        }
    }

    #[test]
    fn test_integer_zero_divisors() {
        for a in [i64::MIN, -1, 0, 1, i64::MAX] {
            for (op, action) in [("/", "divide"), ("%", "modulo")] {
                for (expr, span) in
                    applications(op, Value::Prim(Prim::Int(a)), Value::Prim(Prim::Int(0)))
                {
                    let err = eval(&expr, ops_env()).unwrap_err();
                    assert_eq!(
                        err.message,
                        format!("Cannot {action} {a} by 0"),
                        "{a} {op} 0"
                    );
                    assert_eq!(err.primary_span, span);
                }
            }
        }
    }

    #[test]
    fn test_inequality_supported_values() {
        for (a, b, unequal) in [
            (Prim::Int(1), Prim::Int(2), true),
            (Prim::Int(2), Prim::Int(1), true),
            (Prim::Int(1), Prim::Int(1), false),
            (Prim::Int(-2), Prim::Int(-2), false),
            (Prim::Int(-2), Prim::Int(2), true),
            (Prim::Float(1.0), Prim::Float(2.0), true),
            (Prim::Float(1.0), Prim::Float(1.0), false),
            (Prim::Float(0.0), Prim::Float(-0.0), false),
            (Prim::Float(f64::NAN), Prim::Float(f64::NAN), true),
            (Prim::Uint(u64::MAX), Prim::Uint(u64::MAX), false),
            (Prim::Char('a'), Prim::Char('🦀'), true),
            (Prim::Bool(false), Prim::Bool(true), true),
            (Prim::Unit, Prim::Unit, false),
        ] {
            for (op, expected) in [("!=", unequal), ("==", !unequal)] {
                for (expr, _) in applications(op, Value::Prim(a.clone()), Value::Prim(b.clone())) {
                    assert_eq!(
                        eval(&expr, ops_env()),
                        Ok(Value::Prim(Prim::Bool(expected))),
                        "{a} {op} {b}"
                    );
                }
            }
        }
    }

    #[test]
    fn test_float_nan_is_unordered() {
        for op in ["<", "<=", ">", ">="] {
            for (a, b) in [(f64::NAN, 0.0), (0.0, f64::NAN), (f64::NAN, f64::NAN)] {
                for (expr, _) in
                    applications(op, Value::Prim(Prim::Float(a)), Value::Prim(Prim::Float(b)))
                {
                    assert_eq!(eval(&expr, ops_env()), Ok(Value::Prim(Prim::Bool(false))));
                }
            }
        }
    }

    #[test]
    fn test_overflow_in_deferred_and_nested_evaluation() {
        let max = spanned(Expr::Lit(Value::Prim(Prim::Int(i64::MAX))));
        let one = spanned(Expr::Lit(Value::Prim(Prim::Int(1))));
        let overflow = applications(
            "+",
            Value::Prim(Prim::Int(i64::MAX)),
            Value::Prim(Prim::Int(1)),
        )[0]
        .0
        .clone();
        let deferred = spanned(binding(
            "sum",
            call(var("+", 5..6), vec![max.clone(), one.clone()]),
            evaluate(spanned(Expr::Var("sum"))),
        ));
        let variables = spanned(binding(
            "x",
            max.clone(),
            spanned(binding(
                "y",
                one,
                spanned(op(
                    spanned(Expr::Var("x")),
                    var("+", 10..11),
                    spanned(Expr::Var("y")),
                )),
            )),
        ));
        let function = spanned(binding(
            "f",
            Spanned::new(
                function(
                    spanned(vec!["x"]),
                    Spanned::new(
                        op(
                            spanned(Expr::Var("x")),
                            var("*", 20..21),
                            spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
                        ),
                        18..23,
                    ),
                ),
                10..25,
            ),
            evaluate(call(spanned(Expr::Var("f")), vec![max])),
        ));
        let nested = spanned(op(
            spanned(Expr::Lit(Value::Prim(Prim::Int(0)))),
            var("+", 2..3),
            overflow,
        ));
        for expr in [variables, deferred, function, nested] {
            let err = eval(&expr, ops_env()).unwrap_err();
            assert!(
                err.message.starts_with("Integer overflow:"),
                "{expr:?}: {err:?}"
            );
            assert!(
                err.primary_span.start < err.primary_span.end,
                "{expr:?}: {err:?}"
            );
        }
    }

    #[test]
    fn test_float_arithmetic_unchanged() {
        for (a, op, b, expected) in [
            (1.5, "+", 2.5, 4.0),
            (1.5, "-", 2.5, -1.0),
            (1.5, "*", 2.0, 3.0),
            (7.0, "/", -2.0, -3.5),
            (1e308, "*", 1e308, f64::INFINITY),
            (-1e308, "*", 1e308, f64::NEG_INFINITY),
        ] {
            for (expr, _) in
                applications(op, Value::Prim(Prim::Float(a)), Value::Prim(Prim::Float(b)))
            {
                assert_eq!(
                    eval(&expr, ops_env()),
                    Ok(Value::Prim(Prim::Float(expected))),
                    "{a} {op} {b}"
                );
            }
        }

        assert!(matches!(
            eval(&applications("-", Value::Prim(Prim::Float(f64::INFINITY)), Value::Prim(Prim::Float(f64::INFINITY)))[0].0, ops_env()),
            Ok(Value::Prim(Prim::Float(value))) if value.is_nan()
        ));

        for (a, b) in [(1.0, 0.0), (1.0, -0.0), (0.0, 0.0)] {
            for (expr, span) in applications(
                "/",
                Value::Prim(Prim::Float(a)),
                Value::Prim(Prim::Float(b)),
            ) {
                let err = eval(&expr, ops_env()).unwrap_err();
                assert!(
                    err.message.starts_with("Cannot divide"),
                    "{a} / {b}: {err:?}"
                );
                assert_eq!(err.primary_span, span);
            }
        }
    }

    #[test]
    fn test_arithmetic_type_policy_unchanged() {
        for (op, action) in [
            ("+", "add"),
            ("-", "subtract"),
            ("*", "multiply"),
            ("/", "divide"),
            ("%", "modulo"),
        ] {
            for (a, b) in [
                (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Float(2.0))),
                (Value::Prim(Prim::Float(1.0)), Value::Prim(Prim::Int(2))),
                (Value::Prim(Prim::Unit), Value::Prim(Prim::Int(1))),
                (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Unit)),
            ] {
                for (expr, span) in applications(op, a.clone(), b.clone()) {
                    let err = eval(&expr, ops_env()).unwrap_err();
                    assert!(
                        err.message.starts_with(&format!("Cannot {action}")),
                        "{a} {op} {b}: {err:?}"
                    );
                    assert_eq!(err.primary_span, span);
                }
            }
        }

        assert_eq!(
            eval(
                &applications(
                    "%",
                    Value::Prim(Prim::Float(1.0)),
                    Value::Prim(Prim::Float(2.0))
                )[0]
                .0,
                ops_env()
            )
            .unwrap_err()
            .message,
            "Cannot modulo 1 by 2",
        );
    }

    #[test]
    fn test_inequality_rejects_unsupported_values() {
        let closure = Value::Closure(Closure {
            name: None,
            group: Rc::new(RecursionGroup {
                outer_env: Default::default(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    self_name: None,
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec!["x".into()],
                    body: Rc::new(spanned(Expr::Var("x"))),
                }]),
            }),
            closure_index: 0,
        });
        let args: StructArgs<'_> = Rc::from([
            StructArg {
                name: Some("a"),
                value: Rc::new(Value::Prim(Prim::Int(1))),
            },
            StructArg {
                name: Some("b"),
                value: Rc::new(Value::Prim(Prim::Int(2))),
            },
        ]);
        let applied_env = args
            .iter()
            .map(|arg| (arg.name.unwrap(), Rc::clone(&arg.value)))
            .collect();
        let deferred = Value::Struct(Struct {
            self_alias: None,
            ctor: DefinitionId::Builtin("+"),
            name: Some("+"),
            body: Rc::new(spanned(Expr::Lit(Value::Prim(Prim::Int(3))))),
            args,
            applied_env,
            initial_fields: Rc::from(["a", "b"]),
        });
        for (a, b) in [
            (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Float(1.0))),
            (Value::Prim(Prim::Float(1.0)), Value::Prim(Prim::Int(1))),
            (Value::Prim(Prim::Unit), Value::Prim(Prim::Int(1))),
            (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Unit)),
            (Value::Prim(Prim::Unit), Value::Prim(Prim::Float(1.0))),
            (Value::Prim(Prim::Float(1.0)), Value::Prim(Prim::Unit)),
            (Value::Prim(Prim::Int(1)), closure),
            (Value::Prim(Prim::Int(1)), deferred),
        ] {
            for (op, comparison) in [("!=", "inequality"), ("==", "equality")] {
                for (expr, span) in applications(op, a.clone(), b.clone()) {
                    let err = eval(&expr, ops_env()).unwrap_err();
                    assert!(
                        err.message.starts_with("Cannot compare "),
                        "{a} {op} {b}: {err:?}"
                    );
                    assert!(
                        err.message.ends_with(&format!(" for {comparison}")),
                        "{a} {op} {b}: {err:?}"
                    );
                    assert_eq!(err.primary_span, span);
                }
            }
        }
    }

    #[test]
    fn test_inequality_application_remains_explicit() {
        for value in [Value::Prim(Prim::Int(2)), Value::Prim(Prim::Float(1.0))] {
            let expr = call(
                spanned(Expr::Var("!=")),
                vec![
                    spanned(Expr::Lit(Value::Prim(Prim::Int(1)))),
                    spanned(Expr::Lit(value.clone())),
                ],
            );
            let result = eval(&expr, ops_env());
            assert!(
                matches!(result, Ok(Value::Struct(Struct { name: Some("!="), ref args, .. }))
                    if args.iter().map(|arg| (arg.name, arg.value.as_ref()))
                        .eq([(Some("a"), &Value::Prim(Prim::Int(1))), (Some("b"), &value)])),
                "{expr:?}: {result:?}"
            );
        }
    }

    #[test]
    fn test_inequality_does_not_depend_on_shadowed_equality() {
        let equality = spanned(function(
            spanned(vec!["a", "b"]),
            spanned(Expr::Lit(Value::Prim(Prim::Bool(false)))),
        ));
        let inequality = applications("!=", Value::Prim(Prim::Int(1)), Value::Prim(Prim::Int(1)))
            [0]
        .0
        .clone();
        let expr = spanned(binding("==", equality, inequality));
        assert_eq!(eval(&expr, ops_env()), Ok(Value::Prim(Prim::Bool(false))));
    }
}
