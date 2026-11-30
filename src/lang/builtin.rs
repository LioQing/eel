use std::{cmp::Ordering, mem::discriminant, rc::Rc};

use super::{declare::*, diagnostic::Diagnostic};

fn closure<'src>(
    name: &'src str,
    env: Env<'src>,
    params: Vec<Spanned<Patt<'src>>>,
    body: Expr<'src>,
) -> Value<'src> {
    Value::Closure(Closure {
        name: Some(name),
        group: Rc::new(ClosureGroup {
            env,
            members: Box::new([ClosureDef {
                id: DefinitionId::Builtin(name),
                rec_name: None,
                params,
                body: Rc::new(Spanned::new(body, 0..0)),
            }]),
        }),
        member: 0,
    })
}

macro_rules! builtin {
    ($name:literal $expr:ident $env:ident [$($param:ident),* $(,)?] => $body:expr) => {
        (
            $name,
            closure(
                $name,
                Env::new(),
                vec![$(stringify!($param).into()),*],
                Expr::Builtin(|expr, env| {
                    #[allow(unused_variables)]
                    let $expr = expr;
                    #[allow(unused_variables)]
                    let $env = env;
                    $(
                        #[allow(unused_variables)]
                        let $param = env.get(stringify!($param))
                            .map(Rc::as_ref)
                            .ok_or_else(|| Diagnostic::new(
                                expr.span, format!("Variable `{}` not found", stringify!($param)),
                            ))?;
                    )*
                    $body
                }),
            ),
        )
    };
    ($name:literal $expr:ident $env:ident [$($param:ident),* $(,)?] in $body:literal) => {{
        let src = $body;

        let toks = crate::lang::lex::lexer().parse(src).unwrap();

        let (expr, _) = crate::lang::parse::expr_and_item_parsers();
        let syntax = expr
            .parse(
                toks.as_slice()
                    .map((src.len()..src.len()).into(), Spanned::as_parts),
            )
            .unwrap();
        let ast = crate::lang::fixity::resolve(syntax, &[]);

        (
            $name,
            closure($name, Env::new(), vec![$(stringify!($param).into()),*], ast.value),
        )
    }}
}

pub fn with_span<'src>(mut body: Rc<Spanned<Expr<'src>>>, span: Span) -> Rc<Spanned<Expr<'src>>> {
    fn set_expr_span(expr: &mut Spanned<Expr<'_>>, span: Span) {
        expr.span = span;
        match &mut expr.value {
            Expr::Tuple(elements) => {
                for element in elements {
                    set_expr_span(element, span);
                }
            }
            Expr::Call(Call { callee, args, .. }) => {
                set_expr_span(callee, span);
                args.span = span;
                for arg in &mut args.value {
                    set_expr_span(arg, span);
                }
            }
            Expr::Eval(Eval { operand, field }) => {
                set_expr_span(operand, span);
                if let Some(field) = field {
                    field.span = span;
                }
            }
            Expr::Fn(FnExpr { params, body }) => {
                set_param_spans(params, span);
                set_expr_span(Rc::make_mut(body), span);
            }
            Expr::If(If {
                condition,
                then_branch,
                else_branch,
            }) => {
                set_expr_span(condition, span);
                set_expr_span(then_branch, span);
                set_expr_span(else_branch, span);
            }
            Expr::Case(Case { scrutinee, arms }) => {
                set_expr_span(scrutinee, span);
                arms.span = span;
                for CaseArm { patt, body } in &mut arms.value {
                    set_patt_span(patt, span);
                    set_expr_span(body, span);
                }
            }
            Expr::Let(Let { patt, init, body }) => {
                set_patt_span(patt, span);
                set_expr_span(init, span);
                set_expr_span(body, span);
            }
            Expr::LetRec(LetRec { bindings, body }) => {
                for binding in bindings {
                    binding.binder.span = span;
                    set_param_spans(&mut binding.params, span);
                    set_expr_span(Rc::make_mut(&mut binding.body), span);
                }
                set_expr_span(body, span);
            }
            Expr::Scope(body) => set_expr_span(body, span),
            Expr::Err | Expr::Lit(_) | Expr::Var(_) | Expr::Mod(_) | Expr::Builtin(_) => {}
        }
    }

    fn set_param_spans(params: &mut Params<'_>, span: Span) {
        params.span = span;
        for patt in &mut params.value {
            set_patt_span(patt, span);
        }
    }

    fn set_patt_span(patt: &mut Spanned<Patt<'_>>, span: Span) {
        patt.span = span;
        match &mut patt.value {
            Patt::Tuple(elements) | Patt::Or(elements) | Patt::FnSignature(elements) => {
                for element in elements {
                    set_patt_span(element, span);
                }
            }
            Patt::Struct(_) | Patt::StructWildcard(_) => {
                let members = match &mut patt.value {
                    Patt::Struct(p) => {
                        set_param_spans(&mut p.args, span);
                        &mut p.members
                    }
                    Patt::StructWildcard(members) => members,
                    _ => unreachable!(),
                };
                if let Some(members) = members {
                    for (_, patt) in &mut members.fields {
                        set_patt_span(patt, span);
                    }
                }
            }
            Patt::Alias(AliasPatt { binder, patt }) => {
                binder.span = span;
                set_patt_span(patt, span);
            }
            Patt::Var(_)
            | Patt::Wildcard
            | Patt::Lit(_)
            | Patt::Is(_)
            | Patt::Rest
            | Patt::FnNamed(_) => {}
        }
    }

    // Builtin bodies use an empty outer span to mark their internal source.
    // None of their descendant spans may be interpreted as user-source offsets.
    if body.span.end == 0 {
        set_expr_span(Rc::make_mut(&mut body), span);
    }

    body
}

fn primitive_eq(a: &Value<'_>, b: &Value<'_>) -> Option<bool> {
    match (a, b) {
        (Value::Prim(a), Value::Prim(b)) if discriminant(a) == discriminant(b) => Some(a == b),
        _ => None,
    }
}

fn primitive_ordered_cmp(
    a: &Value<'_>,
    b: &Value<'_>,
    test: impl FnOnce(Ordering) -> bool,
) -> Option<bool> {
    use Prim::{Char, Float, Int, Uint};

    let (Value::Prim(a), Value::Prim(b)) = (a, b) else {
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
    callee: Prim,
    field: Spanned<&str>,
) -> Result<Value<'src>, Diagnostic> {
    const CALEE: &str = "self";

    fn convert<'src>(
        span: Span,
        env: &Env<'src>,
        target: PrimType,
    ) -> Result<Value<'src>, Diagnostic> {
        let Some(Value::Prim(callee)) = env.get(CALEE).map(Rc::as_ref) else {
            unreachable!("Primitive conversion must have a captured receiver");
        };

        primitive_conversion(callee, target)
            .map(Value::Prim)
            .map_err(|reason| {
                Diagnostic::new(
                    span,
                    format!(
                        "Cannot convert `{callee}` from {} to {target}: {reason}",
                        callee.prim_type()
                    ),
                )
            })
    }

    let (name, body) = match field.value {
        "to_float" => (
            "to_float",
            Expr::Builtin(|expr, env| convert(expr.span, env, PrimType::Float)),
        ),
        "to_int" => (
            "to_int",
            Expr::Builtin(|expr, env| convert(expr.span, env, PrimType::Int)),
        ),
        "to_uint" => (
            "to_uint",
            Expr::Builtin(|expr, env| convert(expr.span, env, PrimType::Uint)),
        ),
        "to_char" => (
            "to_char",
            Expr::Builtin(|expr, env| convert(expr.span, env, PrimType::Char)),
        ),
        name => {
            return Err(Diagnostic::new(
                field.span,
                format!(
                    "Primitive type {} has no field `{name}`",
                    callee.prim_type()
                ),
            ));
        }
    };

    let env = Env::new().insert(CALEE, Rc::new(Value::Prim(callee)));
    Ok(closure(name, env, vec![], body))
}

pub fn env<'src>() -> Env<'src> {
    use Prim::{Bool, Float, Int, Uint};

    // Arithmetic operator
    let add = builtin!("+" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Int(a)), Value::Prim(Int(b))) => a.checked_add(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Integer overflow: {a} + {b}"))),
            (Value::Prim(Uint(a)), Value::Prim(Uint(b))) => a.checked_add(*b)
                .map(|value| Value::Prim(Uint(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Unsigned integer overflow: {a}u + {b}u"))),
            (Value::Prim(Float(a)), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a + b))),
            _ => Err(Diagnostic::new(expr.span, format!("Cannot add {a} and {b}"))),
        }
    });
    let sub = builtin!("-" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Int(a)), Value::Prim(Int(b))) => a.checked_sub(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Integer overflow: {a} - {b}"))),
            (Value::Prim(Uint(a)), Value::Prim(Uint(b))) => a.checked_sub(*b)
                .map(|value| Value::Prim(Uint(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Unsigned integer underflow: {a}u - {b}u"))),
            (Value::Prim(Float(a)), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a - b))),
            _ => Err(Diagnostic::new(expr.span, format!("Cannot subtract {b} from {a}"))),
        }
    });
    let mul = builtin!("*" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Int(a)), Value::Prim(Int(b))) => a.checked_mul(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Integer overflow: {a} * {b}"))),
            (Value::Prim(Uint(a)), Value::Prim(Uint(b))) => a.checked_mul(*b)
                .map(|value| Value::Prim(Uint(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Unsigned integer overflow: {a}u * {b}u"))),
            (Value::Prim(Float(a)), Value::Prim(Float(b))) => Ok(Value::Prim(Float(a * b))),
            _ => Err(Diagnostic::new(expr.span, format!("Cannot multiply {a} and {b}"))),
        }
    });
    let div = builtin!("/" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Int(a)), Value::Prim(Int(b))) if *b != 0 => a.checked_div(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Integer overflow: {a} / {b}"))),
            (Value::Prim(Uint(a)), Value::Prim(Uint(b))) if *b != 0 => Ok(Value::Prim(Uint(a / b))),
            (Value::Prim(Float(a)), Value::Prim(Float(b))) if *b != 0.0 => Ok(Value::Prim(Float(a / b))),
            _ => Err(Diagnostic::new(expr.span, format!("Cannot divide {a} by {b}"))),
        }
    });
    let rem = builtin!("%" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Int(a)), Value::Prim(Int(b))) if *b != 0 => a.checked_rem(*b)
                .map(|value| Value::Prim(Int(value)))
                .ok_or_else(|| Diagnostic::new(expr.span, format!("Integer overflow: {a} % {b}"))),
            (Value::Prim(Uint(a)), Value::Prim(Uint(b))) if *b != 0 => Ok(Value::Prim(Uint(a % b))),
            _ => Err(Diagnostic::new(expr.span, format!("Cannot modulo {a} by {b}"))),
        }
    });

    macro_rules! bitwise {
        ($name:literal, $op:tt) => {
            builtin!($name expr env [a, b] => {
                match (a, b) {
                    (Value::Prim(Int(a)), Value::Prim(Int(b))) => Ok(Value::Prim(Int(*a $op *b))),
                    (Value::Prim(Uint(a)), Value::Prim(Uint(b))) => Ok(Value::Prim(Uint(*a $op *b))),
                    (Value::Prim(Bool(a)), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a $op *b))),
                    _ => Err(Diagnostic::new(
                        expr.span,
                        format!("Expected two integers of the same type or two booleans for `{}`, but got {a} and {b}", $name),
                    )),
                }
            })
        };
    }

    let bit_and = bitwise!("&", &);
    let bit_or = bitwise!("|", |);
    let bit_xor = bitwise!("^", ^);

    let complement = builtin!("complement" expr env [value] => {
        match value {
            Value::Prim(Int(value)) => Ok(Value::Prim(Int(!value))),
            Value::Prim(Uint(value)) => Ok(Value::Prim(Uint(!value))),
            Value::Prim(Bool(value)) => Ok(Value::Prim(Bool(!value))),
            _ => Err(Diagnostic::new(
                expr.span,
                format!("Expected an integer or boolean for `complement`, but got {value}"),
            )),
        }
    });

    macro_rules! shift {
        ($name:literal, $op:tt) => {
            builtin!($name expr env [a, b] => {
                let type_error = || Diagnostic::new(
                    expr.span,
                    format!("Expected integer operands for `{}`, but got {a} and {b}", $name),
                );
                let count = match b {
                    Value::Prim(Int(count)) => u32::try_from(*count).ok(),
                    Value::Prim(Uint(count)) => u32::try_from(*count).ok(),
                    _ => return Err(type_error()),
                }
                .filter(|count| *count < u64::BITS)
                .ok_or_else(|| Diagnostic::new(
                    expr.span,
                    format!("Expected shift count for `{}` to be in 0..=63, but got {b}", $name),
                ))?;
                match a {
                    Value::Prim(Int(a)) => Ok(Value::Prim(Int(*a $op count))),
                    Value::Prim(Uint(a)) => Ok(Value::Prim(Uint(*a $op count))),
                    _ => Err(type_error()),
                }
            })
        };
    }

    let shl = shift!("<<", <<);
    let shr = shift!(">>", >>);

    // Comparison operator
    let eq = builtin!("==" expr env [a, b] => {
        primitive_eq(a, b)
            .map(|equal| Value::Prim(Bool(equal)))
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Cannot compare {a} and {b} for equality")))
    });
    let ne = builtin!("!=" expr env [a, b] => {
        primitive_eq(a, b)
            .map(|equal| Value::Prim(Bool(!equal)))
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Cannot compare {a} and {b} for inequality")))
    });
    let gt = builtin!(">" expr env [a, b] => {
        primitive_ordered_cmp(a, b, Ordering::is_gt)
            .map(|result| Value::Prim(Bool(result)))
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Cannot compare {a} and {b} for greater than")))
    });
    let lt = builtin!("<" expr env [a, b] => {
        primitive_ordered_cmp(a, b, Ordering::is_lt)
            .map(|result| Value::Prim(Bool(result)))
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Cannot compare {a} and {b} for less than")))
    });
    let ge = builtin!(">=" expr env [a, b] => {
        primitive_ordered_cmp(a, b, Ordering::is_ge)
            .map(|result| Value::Prim(Bool(result)))
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Cannot compare {a} and {b} for greater than or equal")))
    });
    let le = builtin!("<=" expr env [a, b] => {
        primitive_ordered_cmp(a, b, Ordering::is_le)
            .map(|result| Value::Prim(Bool(result)))
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Cannot compare {a} and {b} for less than or equal")))
    });

    // Logical operators and negation use ordinary eager function application.
    let and = builtin!("&&" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Bool(a)), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a && *b))),
            _ => Err(Diagnostic::new(expr.span, format!("Expected booleans for `&&`, but got {a} and {b}"))),
        }
    });
    let or = builtin!("||" expr env [a, b] => {
        match (a, b) {
            (Value::Prim(Bool(a)), Value::Prim(Bool(b))) => Ok(Value::Prim(Bool(*a || *b))),
            _ => Err(Diagnostic::new(expr.span, format!("Expected booleans for `||`, but got {a} and {b}"))),
        }
    });
    let not = builtin!("not" expr env [value] => {
        match value {
            Value::Prim(Bool(value)) => Ok(Value::Prim(Bool(!value))),
            _ => Err(Diagnostic::new(expr.span, format!("Expected a boolean for `not`, but got {value}"))),
        }
    });

    let error = builtin!("error" expr env [] => Err(Diagnostic::new(expr.span, "Explicit error")));

    [
        add, sub, mul, div, rem, bit_and, bit_or, bit_xor, complement, shl, shr, eq, ne, gt, lt,
        ge, le, and, or, not, error,
    ]
    .into_iter()
    .map(|(name, value)| (name, Rc::new(value)))
    .collect()
}

#[cfg(test)]
mod tests {
    use ariadne::{Label, Report, ReportKind, sources};
    use chumsky::prelude::*;

    use super::*;
    use crate::lang::interp;

    fn eval<'src>(expr: &Spanned<Expr<'src>>, env: Env<'src>) -> Result<Value<'src>, Diagnostic> {
        let mut no_module_loader = |_, span| Err(Diagnostic::new(span, "No module loader"));
        let mut modules = ModuleContext::new(&mut no_module_loader);
        interp::eval(expr, env, &mut modules)
    }

    fn spanned<T: Clone>(value: T) -> Spanned<T> {
        Spanned::new(value, 0..0)
    }

    fn call<'src>(
        func: Spanned<Expr<'src>>,
        args: Vec<Spanned<Expr<'src>>>,
    ) -> Spanned<Expr<'src>> {
        spanned(Expr::Call(Call {
            origin: CallOrigin::Ordinary,
            callee: Box::new(func),
            args: spanned(args),
        }))
    }

    fn evaluate(operand: Spanned<Expr<'_>>) -> Spanned<Expr<'_>> {
        spanned(Expr::Eval(Eval::new(operand, None)))
    }

    fn var(name: &str, span: std::ops::Range<usize>) -> Spanned<Expr<'_>> {
        Spanned::new(Expr::Var(name), span)
    }

    fn op<'src>(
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

    fn binding<'src>(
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

    fn function<'src>(params: Spanned<Vec<&'src str>>, body: Spanned<Expr<'src>>) -> Expr<'src> {
        Expr::Fn(FnExpr {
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

    fn case<'src>(
        scrutinee: Spanned<Expr<'src>>,
        arms: Spanned<Vec<CaseArm<'src, Expr<'src>>>>,
    ) -> Expr<'src> {
        Expr::Case(Case {
            scrutinee: Box::new(scrutinee),
            arms,
        })
    }

    fn arm<'src>(
        patt: Spanned<Patt<'src>>,
        body: Spanned<Expr<'src>>,
    ) -> CaseArm<'src, Expr<'src>> {
        CaseArm {
            patt,
            body: Box::new(body),
        }
    }

    fn eel_builtin<'src>(
        name: &'src str,
        params: Vec<&'src str>,
        body: Spanned<Expr<'src>>,
    ) -> (&'src str, Value<'src>) {
        (
            name,
            Value::Closure(Closure {
                name: Some(name),
                group: Rc::new(ClosureGroup {
                    env: Default::default(),
                    members: Box::new([ClosureDef {
                        id: DefinitionId::Builtin(name),
                        rec_name: None,
                        params: params.into_iter().map(Into::into).collect(),
                        body: Rc::new(Spanned::new(body.value, 0..0)),
                    }]),
                }),
                member: 0,
            }),
        )
    }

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

    fn assert_call_error<'src>(
        src: &'src str,
        expr: Spanned<Expr<'src>>,
        builtin: (&'src str, Value<'src>),
        expected: Span,
        msg: &str,
    ) {
        let env = Env::new().insert(builtin.0, Rc::new(builtin.1));
        let error = eval(&expr, env).unwrap_err();
        assert_eq!(error.message, msg);
        assert_eq!(error.primary_span, expected);
        assert!(src.get(error.primary_span.into_range()).is_some());

        // Exercise Ariadne's byte-indexed rendering, not only the error payload.
        let mut output = Vec::new();
        Report::build(
            ReportKind::Error,
            ("caller", error.primary_span.into_range()),
        )
        .with_config(ariadne::Config::new().with_index_type(ariadne::IndexType::Byte))
        .with_message(&error.message)
        .with_label(
            Label::new(("caller", error.primary_span.into_range())).with_message(&error.message),
        )
        .finish()
        .write(sources([("caller", src)]), &mut output)
        .unwrap();
        assert!(String::from_utf8(output).unwrap().contains(msg));
    }

    #[test]
    fn test_eel_builtin_marks_internal_body() {
        let (name, value) = builtin!("b" expr env [a, b] in "a + b");
        let expected = spanned(op(var("a", 0..1), var("+", 2..3), var("b", 4..5)));
        assert_eq!(name, "b");
        assert_eq!(
            value,
            Value::Closure(Closure {
                name: Some("b"),
                group: Rc::new(ClosureGroup {
                    env: Default::default(),
                    members: Box::new([ClosureDef {
                        id: DefinitionId::Builtin("b"),
                        rec_name: None,
                        params: vec!["a".into(), "b".into()],
                        body: Rc::new(expected),
                    }]),
                }),
                member: 0,
            })
        );
    }

    #[test]
    fn test_eel_builtin_errors_use_infix_and_prefix_call_sites() {
        let infix = spanned(op(
            spanned(Expr::Lit(Value::Prim(Prim::Int(1)))),
            var("b", 2..3),
            spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
        ));
        let prefix = evaluate(call(
            var("b", 0..1),
            vec![
                spanned(Expr::Lit(Value::Prim(Prim::Int(1)))),
                spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
            ],
        ));
        for (src, expr, span) in [("1 b 2", infix, 2..3), ("b(1, 2).", prefix, 0..1)] {
            let body = spanned(case(
                var("a", 5..6),
                Spanned::new(
                    vec![arm(
                        Spanned::new(Patt::Wildcard, 9..10),
                        var("missing_internal", 14..30),
                    )],
                    7..32,
                ),
            ));
            assert_call_error(
                src,
                expr,
                eel_builtin("b", vec!["a", "b"], body),
                span.into(),
                "Variable `missing_internal` not found",
            );
        }
    }

    #[test]
    fn test_eel_builtin_errors_use_utf8_call_site_boundaries() {
        let infix = spanned(op(
            spanned(Expr::Lit(Value::Prim(Prim::Int(1)))),
            var("ðŸ¦€", 2..6),
            spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
        ));
        let prefix = evaluate(call(
            var("ðŸ¦€", 0..4),
            vec![
                spanned(Expr::Lit(Value::Prim(Prim::Int(1)))),
                spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
            ],
        ));
        for (src, expr, span) in [("1 ðŸ¦€ 2", infix, 2..6), ("ðŸ¦€(1, 2).", prefix, 0..4)]
        {
            // The internal operator's 2..5 span would split the caller's emoji.
            assert_call_error(
                src,
                expr,
                eel_builtin(
                    "ðŸ¦€",
                    vec!["a", "b"],
                    spanned(op(var("a", 0..1), var("bad", 2..5), var("b", 6..7))),
                ),
                span.into(),
                "Variable `bad` not found",
            );
        }
    }

    #[test]
    fn test_eel_builtin_remaps_every_ast_span() {
        fn body(span: Span) -> Spanned<Expr<'static>> {
            let var = |name| Spanned::new(Expr::Var(name), span);
            let patt = |value| Spanned::new(value, span);
            let tail = patt(Patt::Struct(StructPatt {
                members: None,
                name: "tail",
                args: Spanned::new(vec![patt(Patt::Var("rest".into()))], span),
            }));
            let pair = patt(Patt::Struct(StructPatt {
                members: None,
                name: "pair",
                args: Spanned::new(
                    vec![
                        patt(Patt::Tuple(vec![patt(Patt::Var("head".into()))])),
                        tail,
                    ],
                    span,
                ),
            }));
            let sum = Spanned::new(
                Expr::If(If {
                    condition: Box::new(var("flag")),
                    then_branch: Box::new(Spanned::new(op(var("y"), var("+"), var("head")), span)),
                    else_branch: Box::new(var("head")),
                }),
                span,
            );
            let case = Spanned::new(
                case(
                    var("x"),
                    Spanned::new(
                        vec![
                            arm(pair, sum),
                            arm(
                                patt(Patt::Lit(Value::Prim(Prim::Int(0)))),
                                Spanned::new(Expr::Lit(Value::Prim(Prim::Int(1))), span),
                            ),
                            arm(patt(Patt::Wildcard), var("y")),
                        ],
                        span,
                    ),
                ),
                span,
            );
            let function = Spanned::new(function(Spanned::new(vec!["x", "y"], span), case), span);
            let apply = Spanned::new(
                Expr::Call(Call {
                    origin: CallOrigin::Ordinary,
                    callee: Box::new(var("combine")),
                    args: Spanned::new(vec![var("a"), var("b")], span),
                }),
                span,
            );
            let force = Spanned::new(Expr::Eval(Eval::new(apply, None)), span);
            let tuple = Spanned::new(Expr::Tuple(vec![force]), span);
            Spanned::new(binding("combine", function, tuple), span)
        }
        let mut original = body((50..60).into());
        original.span = (0..0).into();
        let original = Rc::new(original);
        let call_span = (13..17).into();

        assert_eq!(*with_span(Rc::clone(&original), call_span), body(call_span),);
        assert_eq!(original.span, (0..0).into());
        for expr in [
            Expr::Err,
            Expr::Lit(Value::Prim(Prim::Unit)),
            Expr::Builtin(|_, _| Ok(Value::Prim(Prim::Unit))),
        ] {
            let remapped = with_span(Rc::new(spanned(expr)), call_span);
            assert_eq!(remapped.span, call_span);
        }
    }

    #[test]
    fn test_user_function_body_spans_are_preserved() {
        let body = Rc::new(Spanned::new(
            function(
                Spanned::new(vec!["x"], 2..5),
                Spanned::new(
                    Expr::Call(Call {
                        origin: CallOrigin::Ordinary,
                        callee: Box::new(var("missing", 8..15)),
                        args: Spanned::new(vec![var("x", 16..17)], 15..18),
                    }),
                    8..18,
                ),
            ),
            0..20,
        ));
        let call_body = with_span(Rc::clone(&body), (30..34).into());
        assert!(Rc::ptr_eq(&call_body, &body));
    }

    #[test]
    fn test_returned_eel_builtin_function_keeps_original_call_site() {
        let expr = spanned(binding(
            "f",
            evaluate(call(var("b", 8..9), vec![])),
            evaluate(call(
                var("f", 13..14),
                vec![spanned(Expr::Lit(Value::Prim(Prim::Int(0))))],
            )),
        ));
        let body = spanned(function(
            Spanned::new(vec!["x"], 2..5),
            Spanned::new(
                Expr::Call(Call {
                    origin: CallOrigin::Ordinary,
                    callee: Box::new(var("missing_internal", 8..24)),
                    args: Spanned::new(vec![var("x", 25..26)], 24..27),
                }),
                8..27,
            ),
        ));
        assert_call_error(
            "let f = b(). f(0).",
            expr,
            eel_builtin("b", vec![], body),
            (8..9).into(),
            "Variable `missing_internal` not found",
        );
    }

    #[test]
    fn test_eel_builtin_calls_do_not_reuse_previous_call_spans() {
        let expr = spanned(binding(
            "_",
            evaluate(call(
                var("b", 8..9),
                vec![
                    spanned(Expr::Lit(Value::Prim(Prim::Int(0)))),
                    spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
                ],
            )),
            evaluate(call(
                var("b", 17..18),
                vec![
                    spanned(Expr::Lit(Value::Prim(Prim::Int(1)))),
                    spanned(Expr::Lit(Value::Prim(Prim::Int(2)))),
                ],
            )),
        ));
        let body = spanned(case(
            var("a", 5..6),
            Spanned::new(
                vec![
                    arm(
                        Spanned::new(Patt::Lit(Value::Prim(Prim::Int(0))), 9..10),
                        Spanned::new(Expr::Lit(Value::Prim(Prim::Int(0))), 14..15),
                    ),
                    arm(
                        Spanned::new(Patt::Wildcard, 16..17),
                        var("missing_internal", 21..37),
                    ),
                ],
                7..39,
            ),
        ));
        assert_call_error(
            "let _ = b(0, 2). b(1, 2).",
            expr,
            eel_builtin("b", vec!["a", "b"], body),
            (17..18).into(),
            "Variable `missing_internal` not found",
        );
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
                    eval(&expr, env()),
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
                    eval(&expr, env()),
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
                    let err = eval(&expr, env()).unwrap_err();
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
                        eval(&expr, env()),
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
                    assert_eq!(eval(&expr, env()), Ok(Value::Prim(Prim::Bool(false))));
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
            let err = eval(&expr, env()).unwrap_err();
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
                    eval(&expr, env()),
                    Ok(Value::Prim(Prim::Float(expected))),
                    "{a} {op} {b}"
                );
            }
        }

        assert!(matches!(
            eval(&applications("-", Value::Prim(Prim::Float(f64::INFINITY)), Value::Prim(Prim::Float(f64::INFINITY)))[0].0, env()),
            Ok(Value::Prim(Prim::Float(value))) if value.is_nan()
        ));

        for (a, b) in [(1.0, 0.0), (1.0, -0.0), (0.0, 0.0)] {
            for (expr, span) in applications(
                "/",
                Value::Prim(Prim::Float(a)),
                Value::Prim(Prim::Float(b)),
            ) {
                let err = eval(&expr, env()).unwrap_err();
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
                    let err = eval(&expr, env()).unwrap_err();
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
                env()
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
            group: Rc::new(ClosureGroup {
                env: Default::default(),
                members: Box::new([ClosureDef {
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec!["x".into()],
                    body: Rc::new(spanned(Expr::Var("x"))),
                }]),
            }),
            member: 0,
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
            ctor: DefinitionId::Builtin("+"),
            name: Some("+"),
            body: Rc::new(spanned(Expr::Lit(Value::Prim(Prim::Int(3))))),
            args,
            applied_env,
            param_names: Rc::from(["a", "b"]),
        });
        for (a, b) in [
            (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Float(1.0))),
            (Value::Prim(Prim::Float(1.0)), Value::Prim(Prim::Int(1))),
            (Value::Prim(Prim::Unit), Value::Prim(Prim::Int(1))),
            (Value::Prim(Prim::Int(1)), Value::Prim(Prim::Unit)),
            (Value::Prim(Prim::Unit), Value::Prim(Prim::Float(1.0))),
            (Value::Prim(Prim::Float(1.0)), Value::Prim(Prim::Unit)),
            (closure.clone(), closure.clone()),
            (deferred.clone(), deferred.clone()),
            (closure, Value::Prim(Prim::Int(1))),
            (Value::Prim(Prim::Int(1)), deferred),
        ] {
            for (op, comparison) in [("!=", "inequality"), ("==", "equality")] {
                for (expr, span) in applications(op, a.clone(), b.clone()) {
                    let err = eval(&expr, env()).unwrap_err();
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
            let result = eval(&expr, env());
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
        assert_eq!(eval(&expr, env()), Ok(Value::Prim(Prim::Bool(false))));
    }
}
