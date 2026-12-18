use std::rc::Rc;

use crate::lang::declare::*;

/// Marks the bundled operator forwarding bodies as internal.
pub fn mark_operator_forwarders(expr: &mut Expr<'_>) {
    if let Expr::LetRec(LetRec { bindings, .. }) = expr {
        for binding in bindings {
            if let Expr::Fn(FnExpr { body, .. }) = &mut binding.init.value {
                Rc::make_mut(body).span = (0..0).into();
            }
        }
    }
}

/// Keep the public parameter patterns in bundled source, but attribute errors
/// in each private intrinsic call to the caller of the method.
pub fn mark_primitive_method_bodies(mut expr: &mut Expr<'_>) {
    while let Expr::Let(binding) = expr {
        expr = &mut binding.body.value;
    }
    if let Expr::LetRec(LetRec { bindings, .. }) = expr {
        for binding in bindings {
            let Expr::Fn(factory) = &mut binding.init.value else {
                continue;
            };
            let body = &mut Rc::make_mut(&mut factory.body).value;
            if let Expr::Mod(methods) = body {
                mark_methods(&mut Rc::make_mut(methods).value);
            } else {
                mark_methods(body);
            }
        }
    }
}

/// Forward through both the derived method and its private order helper.
pub fn mark_comparison_forwarders(expr: &mut Expr<'_>) {
    if let Expr::LetRec(group) = expr {
        for binding in &mut group.bindings {
            let Expr::Fn(factory) = &mut binding.init.value else {
                continue;
            };
            match binding.binder.value.name {
                "cmp" => Rc::make_mut(&mut factory.body).span = (0..0).into(),
                "cmp_methods" => {
                    if let Expr::Mod(body) = &mut Rc::make_mut(&mut factory.body).value {
                        mark_methods(&mut Rc::make_mut(body).value);
                    }
                }
                _ => {}
            }
        }
    }
}

fn mark_methods(mut expr: &mut Expr<'_>) {
    while let Expr::Let(Let { init, body, .. }) = expr {
        if let Expr::Fn(method) = &mut init.value {
            Rc::make_mut(&mut method.body).span = (0..0).into();
        }
        expr = &mut body.value;
    }
}

pub fn with_span<'src>(mut body: Rc<Spanned<Expr<'src>>>, span: Span) -> Rc<Spanned<Expr<'src>>> {
    fn set_expr_span(expr: &mut Spanned<Expr<'_>>, span: Span) {
        expr.span = span;
        match &mut expr.value {
            Expr::Template(template) => set_template_span(Rc::make_mut(template), span),
            Expr::Tuple(elements) | Expr::Array(elements) => {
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
            Expr::Mod(body) => set_expr_span(Rc::make_mut(body), span),
            Expr::Fn(FnExpr { params, body, .. }) => {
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
                for CaseArm { patt, guard, body } in &mut arms.value {
                    set_patt_span(patt, span);
                    if let Some(guard) = guard {
                        set_expr_span(guard, span);
                    }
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
                    set_expr_span(&mut binding.init, span);
                }
                set_expr_span(body, span);
            }
            Expr::Scope(body) => set_expr_span(body, span),
            Expr::Err
            | Expr::Lit(_)
            | Expr::Str(_)
            | Expr::Var(_)
            | Expr::Iter(_)
            | Expr::Builtin(_) => {}
        }
    }

    fn set_template_span(template: &mut Template<'_, Expr<'_>>, span: Span) {
        set_patt_span(&mut template.pattern, span);
        if let Some(guard) = &mut template.guard {
            set_expr_span(guard, span);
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
            Patt::Tuple(elements)
            | Patt::Array(elements)
            | Patt::Or(elements)
            | Patt::Union(elements) => {
                for element in elements {
                    set_patt_span(element, span);
                }
            }
            Patt::Members(_, members) => {
                for (_, patt) in &mut members.fields {
                    set_patt_span(patt, span);
                }
            }
            Patt::FnSignature(args, members) | Patt::Struct(StructPatt { args, members, .. }) => {
                set_param_spans(args, span);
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
            Patt::TemplateTag(TemplateTag::Inline(template)) => {
                set_template_span(Rc::make_mut(template), span);
            }
            Patt::Var(_)
            | Patt::TemplateTag(TemplateTag::Named(_))
            | Patt::FnName(_)
            | Patt::ModName(_)
            | Patt::Wildcard
            | Patt::Lit(_)
            | Patt::Str(_)
            | Patt::Rest => {}
        }
    }

    // Builtin bodies use an empty outer span to mark their internal source.
    // None of their descendant spans may be interpreted as user-source offsets.
    if body.span.end == 0 {
        set_expr_span(Rc::make_mut(&mut body), span);
    }

    body
}

#[cfg(test)]
mod tests {
    use ariadne::{Label, Report, ReportKind, sources};

    use super::*;
    use crate::lang::{
        builtin::tests::{binding, call, evaluate, function, op, spanned, var},
        interp::eval,
    };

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
            guard: None,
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
            Value::Definition(Definition::Function(Closure {
                name: Some(name),
                group: Rc::new(RecursionGroup {
                    modules: Default::default(),
                    outer_env: Default::default(),
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        methods: None,
                        self_name: None,
                        id: DefinitionId::Builtin(name),
                        rec_name: None,
                        params: params.into_iter().map(Into::into).collect(),
                        code: ClosureCode::Body(Rc::new(Spanned::new(body.value, 0..0))),
                    }]),
                }),
                closure_index: 0,
            })),
        )
    }

    fn assert_call_error<'src>(
        src: &'src str,
        expr: Spanned<Expr<'src>>,
        builtin: (&'src str, Value<'src>),
        expected: Span,
        msg: &str,
    ) {
        let env = Env::new().insert(builtin.0, ValueRef::new(builtin.1));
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
                path: None,
                args: Spanned::new(vec![patt(Patt::Var("rest".into()))], span),
            }));
            let pair = patt(Patt::Struct(StructPatt {
                members: None,
                path: Some("pair".into()),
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
            "let f = b().; f(0).",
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
            "let _ = b(0, 2).; b(1, 2).",
            expr,
            eel_builtin("b", vec!["a", "b"], body),
            (17..18).into(),
            "Variable `missing_internal` not found",
        );
    }
}
