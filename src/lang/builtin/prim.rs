use std::cmp::Ordering;

use super::{intrinsic, str, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

// Unspellable bindings to the bundled method factories, not prelude exports.
pub const METHOD_FACTORIES: [(PrimType, &str, &str); 6] = [
    (PrimType::Unit, "primitive unit methods", "unit_methods"),
    (PrimType::Bool, "primitive bool methods", "bool_methods"),
    (PrimType::Char, "primitive char methods", "char_methods"),
    (PrimType::Float, "primitive float methods", "float_methods"),
    (PrimType::Int, "primitive int methods", "int_methods"),
    (PrimType::Uint, "primitive uint methods", "uint_methods"),
];

pub fn method_factory(ty: PrimType) -> &'static str {
    METHOD_FACTORIES
        .iter()
        .find_map(|&(kind, key, _)| (ty == kind).then_some(key))
        .expect("every primitive type has a method factory")
}

fn parse_primitive(text: &str, ty: PrimType) -> Option<Prim> {
    match ty {
        PrimType::Unit => (text == "unit").then_some(Prim::Unit),
        PrimType::Bool => text.parse().ok().map(Prim::Bool),
        PrimType::Char => text.parse().ok().map(Prim::Char),
        PrimType::Float => text.parse().ok().map(Prim::Float),
        PrimType::Int => text.parse().ok().map(Prim::Int),
        PrimType::Uint => text.parse().ok().map(Prim::Uint),
    }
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

pub fn compare(a: &Prim, b: &Prim) -> Option<Ordering> {
    use Prim::*;
    Some(match (a, b) {
        (Unit, Unit) => Ordering::Equal,
        (Bool(a), Bool(b)) => a.cmp(b),
        (Char(a), Char(b)) => a.cmp(b),
        (Int(a), Int(b)) => a.cmp(b),
        (Uint(a), Uint(b)) => a.cmp(b),
        (Float(a), Float(b)) => a.total_cmp(b),
        _ => return None,
    })
}

/// Only successful, same-type operations bypass the standard forwarder.
/// Let the original method report type errors, overflow and division by zero.
pub fn binary(op: &str, a: &Prim, b: &Prim) -> Option<Prim> {
    use Prim::*;
    macro_rules! integer {
        ($a:expr, $b:expr, $kind:ident) => {
            match op {
                "+" => $kind($a.checked_add(*$b)?),
                "-" => $kind($a.checked_sub(*$b)?),
                "*" => $kind($a.checked_mul(*$b)?),
                "/" => $kind($a.checked_div(*$b)?),
                "%" => $kind($a.checked_rem(*$b)?),
                "&" => $kind($a & $b),
                "|" => $kind($a | $b),
                "^" => $kind($a ^ $b),
                _ => return None,
            }
        };
    }
    if let (Float(x), Float(y)) = (a, b) {
        // Operators use IEEE comparisons, unlike cmp's total order.
        return Some(match op {
            "+" => Float(x + y),
            "-" => Float(x - y),
            "*" => Float(x * y),
            "/" if *y != 0.0 => Float(x / y),
            "%" if *y != 0.0 => Float(x % y),
            "==" => Bool(x == y),
            "!=" => Bool(x != y),
            "<" => Bool(x < y),
            "<=" => Bool(x <= y),
            ">" => Bool(x > y),
            ">=" => Bool(x >= y),
            _ => return None,
        });
    }
    Some(match op {
        "==" => Bool(compare(a, b)?.is_eq()),
        "!=" => Bool(compare(a, b)?.is_ne()),
        "<" => Bool(compare(a, b)?.is_lt()),
        "<=" => Bool(compare(a, b)?.is_le()),
        ">" => Bool(compare(a, b)?.is_gt()),
        ">=" => Bool(compare(a, b)?.is_ge()),
        _ => match (a, b) {
            (Int(x), Int(y)) => integer!(x, y, Int),
            (Uint(x), Uint(y)) => integer!(x, y, Uint),
            (Bool(x), Bool(y)) => Bool(match op {
                "&&" => *x && *y,
                "||" => *x || *y,
                _ => return None,
            }),
            _ => return None,
        },
    })
}

fn gcd(mut x: u64, mut y: u64) -> u64 {
    while y != 0 {
        (x, y) = (y, x % y);
    }
    x
}

fn lcm(x: u64, y: u64) -> Option<u64> {
    if x == 0 {
        Some(0)
    } else {
        (x / gcd(x, y)).checked_mul(y)
    }
}

// Widen before multiplying so the product fits even for a 64-bit modulus.
fn mod_pow(mut x: u128, mut exp: u64, modulus: u128) -> u64 {
    let mut result = 1 % modulus;
    while exp != 0 {
        if exp & 1 != 0 {
            result = result * x % modulus;
        }
        x = x * x % modulus;
        exp >>= 1;
    }
    result as u64
}

/// Adds private operation intrinsics to the bundled primitive module.
pub fn install_intrinsics(scope: &mut Env<'_>) {
    use Prim::{Bool, Char, Float, Int, Uint};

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

    // Public parameter matching happens in prim.eel. These checks only guard
    // the contract between the bundled wrappers and the native operations.
    fn invalid_operands(span: Span) -> Diagnostic {
        Diagnostic::new(span, "Invalid operands passed to a primitive intrinsic")
    }

    macro_rules! method {
        ($name:literal [$span:ident, $a:ident $(, $arg:ident)*] => $body:expr) => {
            method!($name [$span, $a $(, $arg)*] [env] => $body)
        };
        ($name:literal [$span:ident, $a:ident $(, $arg:ident)*] [$env:ident $(, $extra:literal)*] => $body:expr) => {
            {
                let name = concat!("__prim_", $name);
                scope.insert_mut(name, intrinsic(
                    name,
                    Env::new(),
                    &["receiver", $(stringify!($arg),)* $($extra,)*],
                    Expr::Builtin(|expr, $env| {
                        let $span = expr.span;
                        let Value::Prim($a) = $env["receiver"].as_ref() else {
                            unreachable!("Primitive intrinsic requires a primitive receiver");
                        };
                        $(let $arg = $env[stringify!($arg)].as_ref();)*
                        $body
                    }),
                ));
            }
        };
    }

    macro_rules! bitwise {
        ($name:literal, $op:tt) => {
            method!($name [span, a, b] => match (a, b) {
                (Int(a), Value::Prim(Int(b))) => Ok(Value::Prim(Int(*a $op *b))),
                (Uint(a), Value::Prim(Uint(b))) => Ok(Value::Prim(Uint(*a $op *b))),
                (Bool(a), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a $op *b))),
                _ => Err(invalid_operands(span)),
            })
        };
    }

    macro_rules! shift {
        ($name:literal, $op:tt) => {
            method!($name [span, a, b] => {
                let count = match b {
                    Value::Prim(Int(count)) => u32::try_from(*count).ok(),
                    Value::Prim(Uint(count)) => u32::try_from(*count).ok(),
                    _ => return Err(invalid_operands(span)),
                }
                .filter(|count| *count < u64::BITS)
                .ok_or_else(|| Diagnostic::new(
                    span,
                    format!("Expected shift count for `{}` to be in 0..=63, but got {b}", stringify!($op)),
                ))?;
                match a {
                    Int(a) => Ok(Value::Prim(Int(*a $op count))),
                    Uint(a) => Ok(Value::Prim(Uint(*a $op count))),
                    _ => Err(invalid_operands(span)),
                }
            })
        };
    }

    macro_rules! float_comparison {
        ($name:literal, $op:tt) => {
            method!($name [span, a, b] => match (a, b) {
                (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Bool(a $op b))),
                _ => Err(invalid_operands(span)),
            })
        };
    }

    macro_rules! option_method {
        ($name:literal [$span:ident, $a:ident, $b:ident] => $body:expr) => {{
            method!($name [$span, $a, $b] [env, "some", "none"] => {
                let value: Option<Prim> = $body;
                wrap_option(value.map(|v| ValueRef::new(Value::Prim(v))), env, $span)
            })
        }};
    }

    macro_rules! checked {
        ($name:literal, $op:ident) => {
            option_method!($name [span, a, b] => match (a, b) {
                (Int(a), Value::Prim(Int(b))) => a.$op(*b).map(Int),
                (Uint(a), Value::Prim(Uint(b))) => a.$op(*b).map(Uint),
                _ => return Err(invalid_operands(span)),
            })
        };
    }

    macro_rules! unary {
        ($name:literal, $input:ident, $output:ident, $op:ident) => {
            method!($name [span, a] => match a {
                $input(a) => Ok(Value::Prim($output(a.$op()))),
                _ => Err(invalid_operands(span)),
            })
        };
    }

    macro_rules! extremum {
        ($name:literal, $op:ident) => {
            method!($name [span, a, b] => match (a, b) {
                (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a.$op(*b)))),
                _ => Err(invalid_operands(span)),
            })
        };
    }

    method!("constructor" [span, value, members] => {
        let Value::Definition(Definition::Module(module)) = members else {
            return Err(invalid_operands(span));
        };
        let ty = value.prim_type();
        Ok(super::closure(
            ty.constructor_name(),
            ty.constructor_id(),
            Env::new(),
            Vec::new(),
            ClosureCode::Constant(ValueRef::new(Value::Prim(value.clone()))),
            Some(module.clone()),
        ))
    });
    method!("try_from_str" [span, value, text, template] [env, "ok", "err"] => {
        let ty = value.prim_type();
        let text = str::require_str(text, span)?;
        let (wrap, parsed) = match parse_primitive(text, ty) {
            Some(parsed) => (&env["ok"], Value::Prim(parsed)),
            None => {
                let message = format!("Cannot parse {text:?} as {ty}");
                (&env["err"], str::with_backing(Some(template), message, span)?)
            }
        };
        interp::eval_unary_function(wrap, ValueRef::new(parsed), span)
    });

    method!("to_float" [span, a] => convert(span, a, PrimType::Float));
    method!("to_int" [span, a] => convert(span, a, PrimType::Int));
    method!("to_uint" [span, a] => convert(span, a, PrimType::Uint));
    method!("to_char" [span, a] => convert(span, a, PrimType::Char));
    method!("format" [span, value] [
        env, "style", "fill", "align", "width", "sign", "alternate", "zero_pad", "precision", "template"
    ] => {
        let text = super::fmt::format_primitive(value, env, span, false)?;
        str::with_backing(Some(&env["template"]), text, span)
    });
    method!("abs" [span, a] => match a {
        Int(a) => a.checked_abs()
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a}.abs()"))),
        Float(a) => Ok(Value::Prim(Float(a.abs()))),
        _ => Err(invalid_operands(span)),
    });
    method!("signum" [span, a] => match a {
        Int(a) => Ok(Value::Prim(Int(a.signum()))),
        Float(a) => Ok(Value::Prim(Float(a.signum()))),
        _ => Err(invalid_operands(span)),
    });
    method!("rem_euclid" [span, a, divisor] => match (a, divisor) {
        (Int(_), Value::Prim(Int(0))) => Err(Diagnostic::new(span, "Zero divisor for `rem_euclid`")),
        (Int(a), Value::Prim(Int(b))) => a.checked_rem_euclid(*b)
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a}.rem_euclid({b})"))),
        _ => Err(invalid_operands(span)),
    });
    checked!("checked_add", checked_add);
    checked!("checked_sub", checked_sub);
    checked!("checked_mul", checked_mul);
    checked!("checked_div", checked_div);
    unary!("floor", Float, Float, floor);
    unary!("ceil", Float, Float, ceil);
    unary!("round", Float, Float, round);
    unary!("sqrt", Float, Float, sqrt);
    unary!("is_finite", Float, Bool, is_finite);
    unary!("is_nan", Float, Bool, is_nan);
    unary!("is_whitespace", Char, Bool, is_whitespace);
    unary!("is_alphabetic", Char, Bool, is_alphabetic);
    unary!("is_ascii_digit", Char, Bool, is_ascii_digit);
    unary!("is_alphanumeric", Char, Bool, is_alphanumeric);
    unary!("is_numeric", Char, Bool, is_numeric);
    unary!("is_lowercase", Char, Bool, is_lowercase);
    unary!("is_uppercase", Char, Bool, is_uppercase);
    unary!("is_ascii", Char, Bool, is_ascii);
    unary!("is_ascii_alphabetic", Char, Bool, is_ascii_alphabetic);
    unary!("is_ascii_alphanumeric", Char, Bool, is_ascii_alphanumeric);
    unary!("is_ascii_lowercase", Char, Bool, is_ascii_lowercase);
    unary!("is_ascii_uppercase", Char, Bool, is_ascii_uppercase);
    unary!("is_ascii_whitespace", Char, Bool, is_ascii_whitespace);
    unary!("is_ascii_hexdigit", Char, Bool, is_ascii_hexdigit);
    unary!("to_ascii_lowercase", Char, Char, to_ascii_lowercase);
    unary!("to_ascii_uppercase", Char, Char, to_ascii_uppercase);
    option_method!("from_digit" [span, digit, radix] => {
        let Value::Prim(Uint(radix @ 2..=36)) = radix else {
            return Err(Diagnostic::new(span, "Expected radix for `from_digit` to be in 2..=36"));
        };
        match digit {
            Int(n) => u32::try_from(*n).ok(),
            Uint(n) => u32::try_from(*n).ok(),
            _ => return Err(invalid_operands(span)),
        }.and_then(|n| char::from_digit(n, *radix as u32)).map(Char)
    });
    unary!("unsigned_abs", Int, Uint, unsigned_abs);
    unary!("is_positive", Int, Bool, is_positive);
    unary!("is_negative", Int, Bool, is_negative);
    unary!("is_power_of_two", Uint, Bool, is_power_of_two);
    method!("checked_abs" [span, a] [env, "some", "none"] => {
        let Int(x) = a else { return Err(invalid_operands(span)) };
        wrap_option(x.checked_abs().map(|n| ValueRef::new(Value::Prim(Int(n)))), env, span)
    });
    method!("next_power_of_two" [span, a] => match a {
        Uint(x) => x.checked_next_power_of_two().map(|v| Value::Prim(Uint(v)))
            .ok_or_else(|| Diagnostic::new(span, "Integer overflow in next_power_of_two")),
        _ => Err(invalid_operands(span)),
    });
    macro_rules! bits {
        ($name:literal, $op:ident) => {
            method!($name [span, x] => {
                let n = match x {
                    Int(n) => n.$op(),
                    Uint(n) => n.$op(),
                    _ => return Err(invalid_operands(span)),
                };
                Ok(Value::Prim(Uint(u64::from(n))))
            });
        }
    }
    bits!("count_ones", count_ones);
    bits!("count_zeros", count_zeros);
    bits!("leading_ones", leading_ones);
    bits!("leading_zeros", leading_zeros);
    bits!("trailing_ones", trailing_ones);
    bits!("trailing_zeros", trailing_zeros);
    method!("reverse_bits" [span, x] => match x {
        Int(n) => Ok(Value::Prim(Int(n.reverse_bits()))),
        Uint(n) => Ok(Value::Prim(Uint(n.reverse_bits()))),
        _ => Err(invalid_operands(span)),
    });
    macro_rules! rotate {
        ($name:literal, $op:ident) => {
            method!($name [span, x, count] => {
                let Value::Prim(Uint(n)) = count else { return Err(invalid_operands(span)) };
                match x {
                    Int(x) => Ok(Value::Prim(Int(x.$op(*n as u32)))),
                    Uint(x) => Ok(Value::Prim(Uint(x.$op(*n as u32)))),
                    _ => Err(invalid_operands(span)),
                }
            });
        }
    }
    rotate!("rotate_left", rotate_left);
    rotate!("rotate_right", rotate_right);
    option_method!("checked_pow" [span, a, exp] => {
        let Value::Prim(Uint(exp)) = exp else { return Err(invalid_operands(span)) };
        // Larger exponents can only fit for 0, 1 and -1. Preserve parity.
        let n = u32::try_from(*exp).unwrap_or(64 + (*exp % 2) as u32);
        match a {
            Int(x) => x.checked_pow(n).map(Int),
            Uint(x) => x.checked_pow(n).map(Uint),
            _ => return Err(invalid_operands(span)),
        }
    });
    method!("mod_pow" [span, x, exp, m] => {
        let Value::Prim(Uint(exp)) = exp else { return Err(invalid_operands(span)) };
        match (x, m) {
            (Int(x), Value::Prim(Int(m))) if *m > 0 => Ok(Value::Prim(Int(
                mod_pow(x.rem_euclid(*m) as u128, *exp, *m as u128) as i64))),
            (Uint(x), Value::Prim(Uint(m))) if *m > 0 => Ok(Value::Prim(Uint(
                mod_pow(*x as u128, *exp, *m as u128)))),
            _ => Err(Diagnostic::new(span, "Expected a positive modulus of the same type")),
        }
    });
    method!("isqrt" [span, x] => match x {
        Int(x) if *x >= 0 => Ok(Value::Prim(Int(x.isqrt()))),
        Uint(x) => Ok(Value::Prim(Uint(x.isqrt()))),
        _ => Err(Diagnostic::new(span, "isqrt requires a nonnegative integer")),
    });
    macro_rules! arithmetic {
        ($name:literal, $op:ident) => {
            method!($name [span, x, y] => match (x, y) {
                (Int(a), Value::Prim(Int(b))) => Ok(Value::Prim(Int(a.$op(*b)))),
                (Uint(a), Value::Prim(Uint(b))) => Ok(Value::Prim(Uint(a.$op(*b)))),
                _ => Err(invalid_operands(span)),
            });
        };
    }
    arithmetic!("saturating_add", saturating_add);
    arithmetic!("saturating_sub", saturating_sub);
    arithmetic!("saturating_mul", saturating_mul);
    arithmetic!("wrapping_add", wrapping_add);
    arithmetic!("wrapping_sub", wrapping_sub);
    arithmetic!("wrapping_mul", wrapping_mul);
    method!("abs_diff" [span, x, y] => match (x, y) {
        (Int(a), Value::Prim(Int(b))) => Ok(Value::Prim(Uint(a.abs_diff(*b)))),
        (Uint(a), Value::Prim(Uint(b))) => Ok(Value::Prim(Uint(a.abs_diff(*b)))),
        _ => Err(invalid_operands(span)),
    });
    method!("ilog" [span, x, y] => {
        let n = match (x, y) {
            (Int(a), Value::Prim(Int(b))) => a.checked_ilog(*b),
            (Uint(a), Value::Prim(Uint(b))) => a.checked_ilog(*b),
            _ => return Err(invalid_operands(span)),
        };
        n.map(|n| Value::Prim(Uint(n.into())))
            .ok_or_else(|| Diagnostic::new(span, "ilog requires a positive value and base >= 2"))
    });
    method!("is_multiple_of" [span, x, y] => {
        let (a,b) = match (x,y) {
            (Int(a), Value::Prim(Int(b))) => (a.unsigned_abs(), b.unsigned_abs()),
            (Uint(a), Value::Prim(Uint(b))) => (*a,*b),
            _ => return Err(invalid_operands(span)),
        };
        Ok(Value::Prim(Bool(a.is_multiple_of(b))))
    });
    macro_rules! fallible_binary {
        ($name:literal, $signed:expr, $unsigned:expr) => {
            method!($name [span, x, y] => {
                let out = match (x,y) {
                    (Int(a), Value::Prim(Int(b))) => $signed(*a,*b).map(Int),
                    (Uint(a), Value::Prim(Uint(b))) => $unsigned(*a,*b).map(Uint),
                    _ => return Err(invalid_operands(span)),
                };
                out.map(Value::Prim).ok_or_else(|| Diagnostic::new(span,
                    concat!("Integer overflow or zero divisor in ", $name)))
            });
        }
    }
    fallible_binary!("div_euclid", i64::checked_div_euclid, u64::checked_div);
    fallible_binary!(
        "div_ceil",
        |a: i64, b: i64| {
            let q = a.checked_div(b)?;
            Some(q + i64::from(a % b != 0 && (a < 0) == (b < 0)))
        },
        |a: u64, b: u64| (b != 0).then(|| a.div_ceil(b))
    );
    fallible_binary!(
        "gcd",
        |a: i64, b: i64| i64::try_from(gcd(a.unsigned_abs(), b.unsigned_abs())).ok(),
        |a, b| Some(gcd(a, b))
    );
    fallible_binary!(
        "lcm",
        |a: i64, b: i64| i64::try_from(lcm(a.unsigned_abs(), b.unsigned_abs())?).ok(),
        lcm
    );
    option_method!("to_digit" [span, a, radix] => {
        let Char(a) = a else {
            return Err(invalid_operands(span));
        };
        let radix = match radix {
            Value::Prim(Int(radix)) => i128::from(*radix),
            Value::Prim(Uint(radix)) => i128::from(*radix),
            _ => return Err(invalid_operands(span)),
        };
        if !(2..=36).contains(&radix) {
            return Err(Diagnostic::new(span, "Expected radix for `to_digit` to be in 2..=36"));
        }
        a.to_digit(radix as u32).map(|value| Uint(u64::from(value)))
    });
    extremum!("min", min);
    extremum!("max", max);
    method!("clamp" [span, a, min, max] => {
        let invalid_bounds = || Diagnostic::new(span, "Expected `clamp` bounds to satisfy min <= max");
        Ok(Value::Prim(match (a, min, max) {
            (Float(a), Value::Prim(Float(min)), Value::Prim(Float(max))) => {
                if min.is_nan() || max.is_nan() || min > max {
                    return Err(invalid_bounds());
                }
                Float(a.clamp(*min, *max))
            }
            _ => return Err(invalid_operands(span)),
        }))
    });
    method!("add" [span, a, b] => match (a, b) {
        (Int(a), Value::Prim(Int(b))) => a.checked_add(*b)
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} + {b}"))),
        (Uint(a), Value::Prim(Uint(b))) => a.checked_add(*b)
            .map(|value| Value::Prim(Uint(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Unsigned integer overflow: {a}u + {b}u"))),
        (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a + b))),
        _ => Err(invalid_operands(span)),
    });
    method!("sub" [span, a, b] => match (a, b) {
        (Int(a), Value::Prim(Int(b))) => a.checked_sub(*b)
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} - {b}"))),
        (Uint(a), Value::Prim(Uint(b))) => a.checked_sub(*b)
            .map(|value| Value::Prim(Uint(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Unsigned integer underflow: {a}u - {b}u"))),
        (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a - b))),
        _ => Err(invalid_operands(span)),
    });
    method!("mul" [span, a, b] => match (a, b) {
        (Int(a), Value::Prim(Int(b))) => a.checked_mul(*b)
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} * {b}"))),
        (Uint(a), Value::Prim(Uint(b))) => a.checked_mul(*b)
            .map(|value| Value::Prim(Uint(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Unsigned integer overflow: {a}u * {b}u"))),
        (Float(a), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a * b))),
        _ => Err(invalid_operands(span)),
    });
    method!("div" [span, a, b] => match (a, b) {
        (Int(a), Value::Prim(Int(b))) if *b != 0 => a.checked_div(*b)
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} / {b}"))),
        (Uint(a), Value::Prim(Uint(b))) if *b != 0 => Ok(Value::Prim(Uint(a / b))),
        (Float(a), Value::Prim(Float(b))) if *b != 0.0 => Ok(Value::Prim(Float(a / b))),
        (Int(_), Value::Prim(Int(0)))
        | (Uint(_), Value::Prim(Uint(0)))
        | (Float(_), Value::Prim(Float(0.0))) => Err(Diagnostic::new(span, format!("Cannot divide {a} by {b}"))),
        _ => Err(invalid_operands(span)),
    });
    method!("mod" [span, a, b] => match (a, b) {
        (Int(a), Value::Prim(Int(b))) if *b != 0 => a.checked_rem(*b)
            .map(|value| Value::Prim(Int(value)))
            .ok_or_else(|| Diagnostic::new(span, format!("Integer overflow: {a} % {b}"))),
        (Uint(a), Value::Prim(Uint(b))) if *b != 0 => Ok(Value::Prim(Uint(a % b))),
        (Float(a), Value::Prim(Float(b))) if *b != 0.0 => Ok(Value::Prim(Float(a % b))),
        (Int(_), Value::Prim(Int(0)))
        | (Uint(_), Value::Prim(Uint(0)))
        | (Float(_), Value::Prim(Float(0.0))) => {
            Err(Diagnostic::new(span, format!("Cannot modulo {a} by {b}")))
        }
        _ => Err(invalid_operands(span)),
    });
    bitwise!("bit_and", &);
    bitwise!("bit_or", |);
    bitwise!("bit_xor", ^);
    shift!("shl", <<);
    shift!("shr", >>);
    method!("cmp" [span, a, b] [env, "less", "equal", "greater"] => {
        let Value::Prim(b) = b else { return Err(invalid_operands(span)) };
        let order = compare(a,b).ok_or_else(|| invalid_operands(span))?;
        super::wrap_ordering(order, env, span)
    });
    // Float operators retain IEEE semantics, independent of total_cmp.
    float_comparison!("eq", ==);
    float_comparison!("ne", !=);
    float_comparison!("gt", >);
    float_comparison!("lt", <);
    float_comparison!("ge", >=);
    float_comparison!("le", <=);
    method!("and" [span, a, b] => match (a, b) {
        (Bool(a), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a && *b))),
        _ => Err(invalid_operands(span)),
    });
    method!("or" [span, a, b] => match (a, b) {
        (Bool(a), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a || *b))),
        _ => Err(invalid_operands(span)),
    });
    method!("not" [span, value] => match value {
        Bool(value) => Ok(Value::Prim(Bool(!value))),
        _ => Err(invalid_operands(span)),
    });
    method!("complement" [span, value] => match value {
        Int(value) => Ok(Value::Prim(Int(!value))),
        Uint(value) => Ok(Value::Prim(Uint(!value))),
        Bool(value) => Ok(Value::Prim(Bool(!value))),
        _ => Err(invalid_operands(span)),
    });
}

#[cfg(test)]
mod tests {
    use std::rc::Rc;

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
    fn test_float_arithmetic() {
        for (a, op, b, expected) in [
            (1.5, "+", 2.5, 4.0),
            (1.5, "-", 2.5, -1.0),
            (1.5, "*", 2.0, 3.0),
            (7.0, "/", -2.0, -3.5),
            (-5.5, "%", 2.0, -1.5),
            (5.5, "%", -2.0, 1.5),
            (5.5, "%", f64::INFINITY, 5.5),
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
            for (op, action) in [("/", "divide"), ("%", "modulo")] {
                for (expr, span) in
                    applications(op, Value::Prim(Prim::Float(a)), Value::Prim(Prim::Float(b)))
                {
                    let err = eval(&expr, ops_env()).unwrap_err();
                    assert!(
                        err.message.starts_with(&format!("Cannot {action}")),
                        "{a} {op} {b}: {err:?}"
                    );
                    assert_eq!(err.primary_span, span);
                }
            }
        }
    }

    #[test]
    fn test_arithmetic_type_policy() {
        for (op, method) in [
            ("+", "add"),
            ("-", "sub"),
            ("*", "mul"),
            ("/", "div"),
            ("%", "mod"),
        ] {
            for (a, b) in [
                (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Float(2.0))),
                (Value::Prim(Prim::Float(1.0)), Value::Prim(Prim::Int(2))),
                (Value::Prim(Prim::Unit), Value::Prim(Prim::Int(1))),
                (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Unit)),
            ] {
                for (expr, span) in applications(op, a.clone(), b.clone()) {
                    let err = eval(&expr, ops_env()).unwrap_err();
                    match &a {
                        Value::Prim(Prim::Unit) => {
                            assert!(err.message.ends_with(&format!("has no field `{method}`")));
                            assert_eq!(err.primary_span, span);
                        }
                        _ => {
                            assert!(
                                err.message.starts_with("Pattern ")
                                    && err.message.contains(" as b did not match"),
                                "{err:?}"
                            );
                            assert_eq!(err.related_labels[0].span, span);
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn test_inequality_rejects_unsupported_values() {
        let closure = Value::Definition(Definition::Function(Closure {
            name: None,
            group: Rc::new(RecursionGroup {
                modules: Default::default(),
                outer_env: Default::default(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    methods: None,
                    self_name: None,
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec!["x".into()],
                    code: ClosureCode::Body(Rc::new(spanned(Expr::Var("x")))),
                }]),
            }),
            closure_index: 0,
        }));
        let args: StructArgs<'_> = Rc::from([
            StructArg {
                name: Some("a"),
                value: ValueRef::new(Value::Prim(Prim::Int(1))),
            },
            StructArg {
                name: Some("b"),
                value: ValueRef::new(Value::Prim(Prim::Int(2))),
            },
        ]);
        let applied_env = args
            .iter()
            .map(|arg| (arg.name.unwrap(), arg.value.clone()))
            .collect();
        let deferred = Value::Struct(Struct {
            self_alias: None,
            ctor: DefinitionId::Builtin("+"),
            name: Some("+"),
            body: Rc::new(spanned(Expr::Lit(Value::Prim(Prim::Int(3))))),
            args,
            applied_env,
            methods: None,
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
            for op in ["!=", "=="] {
                for (expr, span) in applications(op, a.clone(), b.clone()) {
                    let err = eval(&expr, ops_env()).unwrap_err();
                    assert!(
                        err.message.starts_with("Pattern ")
                            && err.message.contains(" as b did not match"),
                        "{a} {op} {b}: {err:?}"
                    );
                    assert_eq!(err.related_labels[0].span, span);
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
