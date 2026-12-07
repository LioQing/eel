use std::rc::Rc;

use super::{builtin, declare::*, diagnostic::Diagnostic};

mod template_comparison;

use self::template_comparison::same_template_tag;

fn insert_recursive_bindings<'src>(env: &mut Env<'src>, group: &Rc<RecursionGroup<'src>>) {
    for (closure_index, closure_def) in group.closures.iter().enumerate() {
        if let Some(name) = closure_def.rec_name {
            let closure = Value::Closure(Closure {
                name: Some(name),
                group: Rc::clone(group),
                closure_index,
            });
            env.insert_mut(name, Rc::new(closure));
        }
    }
    for template_def in &group.templates {
        let template = Value::Template(TemplateValue {
            template: Rc::clone(&template_def.template),
            scope: TemplateScope::Recursive(Rc::clone(group)),
        });
        env.insert_mut(template_def.name, Rc::new(template));
    }
}

impl<'src> TemplateValue<'src> {
    fn definition_scope(&self) -> Env<'src> {
        match &self.scope {
            TemplateScope::Captured(env) => env.clone(),
            TemplateScope::Recursive(group) => {
                let mut env = group.outer_env.clone();
                insert_recursive_bindings(&mut env, group);
                env
            }
        }
    }
}

fn insert_bindings<'src>(env: &mut Env<'src>, bindings: impl IntoIterator<Item = Binding<'src>>) {
    for Binding { name, value } in bindings {
        env.insert_mut(name, value);
    }
}

fn prepare_closure_call<'src, T>(
    closure: &Closure<'src>,
    args: impl ExactSizeIterator<Item = T>,
    mut evaluate: impl FnMut(T) -> Result<(Rc<Value<'src>>, Option<Span>), Diagnostic>,
    call_span: Span,
    callee_span: Span,
) -> Result<Struct<'src>, Diagnostic> {
    let name = closure.name;
    let ClosureDef { params, body, .. } = closure.definition();
    if params.len() != args.len() {
        return Err(Diagnostic::new(
            call_span,
            format!(
                "Expected {} arguments for function {}, but got {}",
                params.len(),
                name.map(|n| format!("`{n}`"))
                    .unwrap_or_else(|| "<anonymous>".to_string()),
                args.len(),
            ),
        ));
    }

    let body = builtin::with_span(Rc::clone(body), callee_span);
    let mut applied_env = closure.group.outer_env.clone();
    insert_recursive_bindings(&mut applied_env, &closure.group);

    let mut param_names = Vec::new();
    let args = params
        .iter()
        .zip(args)
        .map(|(patt, arg)| {
            // Evaluate in the caller's scope, then match with earlier parameters in scope.
            let (value, span) = evaluate(arg)?;
            let bindings =
                require_match(patt, &value, &applied_env).map_err(|error| match span {
                    Some(span) => error.with_related(span, "Argument passed here"),
                    None => error,
                })?;
            param_names.extend(bindings.iter().map(|binding| binding.name));
            insert_bindings(&mut applied_env, bindings);

            let name = match patt.value {
                Patt::Var(binder) => Some(binder.name),
                Patt::Alias(AliasPatt { binder, .. }) => Some(binder.value.name),
                _ => None,
            };

            Ok(StructArg { name, value })
        })
        .collect::<Result<_, Diagnostic>>()?;

    Ok(Struct {
        ctor: closure.definition().id,
        name,
        body,
        args,
        applied_env,
        initial_fields: param_names.into(),
    })
}

fn align_fields<'a, 'src>(
    patterns: &'a [Spanned<Patt<'src>>],
    len: usize,
) -> Option<impl Iterator<Item = (&'a Spanned<Patt<'src>>, usize)>> {
    let (prefix, suffix) = match patterns.iter().position(|p| matches!(p.value, Patt::Rest)) {
        Some(i) if patterns.len() - 1 <= len => (&patterns[..i], &patterns[i + 1..]),
        None if patterns.len() == len => (patterns, &patterns[..0]),
        _ => return None,
    };
    Some(
        prefix
            .iter()
            .zip(0..prefix.len())
            .chain(suffix.iter().zip(len - suffix.len()..len)),
    )
}

fn lookup_field<'src>(
    applied: &Struct<'src>,
    field: &str,
) -> Result<Option<Rc<Value<'src>>>, Diagnostic> {
    let (env, names) = field_scope(applied)?;
    Ok(env.get(field).filter(|_| names.contains(field)).cloned())
}

/// Evaluates the outer declarations without forcing the final expression.
pub fn field_scope<'src>(
    applied: &Struct<'src>,
) -> Result<(Env<'src>, std::collections::HashSet<&'src str>), Diagnostic> {
    let mut applied_env = applied.applied_env.clone();
    let mut names: std::collections::HashSet<_> = applied.initial_fields.iter().copied().collect();
    let mut expr = applied.body.as_ref();
    loop {
        expr = match &expr.value {
            Expr::Let(Let { patt, init, body }) => {
                bind(patt, init, &mut applied_env)?;
                patt.value.visit_binders(&mut |binder| {
                    names.insert(binder.name);
                });
                body
            }
            Expr::LetRec(LetRec { bindings, body }) => {
                bind_rec_group(bindings, &mut applied_env)?;
                names.extend(bindings.iter().map(|binding| binding.binder.value.name));
                body
            }
            _ => break,
        };
    }

    Ok((applied_env, names))
}

fn match_fields<'a, 'src: 'a, T>(
    patterns: &'a [Spanned<Patt<'src>>],
    values: &'a [T],
    value_of: impl Fn(&'a T) -> &'a Rc<Value<'src>>,
    env: &Env<'src>,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    // A structural mismatch rules out this arm, even if an earlier field
    // would be invalid as an operator. Report errors only for a matched arm.
    let mut bindings = Ok(vec![]);
    for (patt, index) in align_fields(patterns, values.len())? {
        let field = match_patt(patt, value_of(&values[index]), env)?;
        bindings = bindings.and_then(|mut bindings| {
            bindings.extend(field?);
            Ok(bindings)
        });
    }
    Some(bindings)
}

fn match_members<'src>(
    members: &Option<MemberPatts<'src>>,
    applied: Option<&Struct<'src>>,
    env: &Env<'src>,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    let Some(members) = members else {
        return Some(Ok(vec![]));
    };

    if members.fields.is_empty() && members.rest {
        return Some(Ok(vec![]));
    }

    let Some(applied) = applied else {
        // Primitives have no destructurable members.
        return members.fields.is_empty().then(|| Ok(vec![]));
    };

    let (scope, names) = match field_scope(applied) {
        Ok(scope) => scope,
        Err(err) => return Some(Err(err)),
    };

    if !members.rest && names.len() != members.fields.len() {
        return None;
    }

    let mut bindings = Ok(vec![]);
    for (name, patt) in &members.fields {
        if !names.contains(name) {
            return None;
        }
        let matched = match_patt(patt, scope.get(name)?, env)?;
        bindings = bindings.and_then(|mut bindings| {
            bindings.extend(matched?);
            Ok(bindings)
        });
    }

    Some(bindings)
}

fn definition_id<'src>(name: &str, env: &Env<'src>) -> Option<DefinitionId<'src>> {
    closure_id(env.get(name)?)
}

fn closure_id<'src>(value: &Value<'src>) -> Option<DefinitionId<'src>> {
    match value {
        Value::Closure(closure) => Some(closure.definition().id),
        _ => None,
    }
}

fn constructor_id<'src>(value: &Value<'src>) -> Option<DefinitionId<'src>> {
    match value {
        Value::PrimCtor(ty) => Some(DefinitionId::Primitive(*ty)),
        _ => closure_id(value),
    }
}

fn resolve_path<'src>(
    path: &PattPath<'src>,
    env: &Env<'src>,
) -> Result<Option<Rc<Value<'src>>>, Diagnostic> {
    let Some(mut value) = env.get(path.root).cloned() else {
        return Ok(None);
    };

    for field in &path.fields {
        let Value::Struct(applied) = value.as_ref() else {
            return Ok(None);
        };
        let Some(member) = lookup_field(applied, field)? else {
            return Ok(None);
        };
        value = member;
    }

    Ok(Some(value))
}

fn same_constructor<'src>(left: &Value<'src>, right: &Value<'src>) -> bool {
    match (left, right) {
        (Value::Template(l), Value::Template(r)) => l.same_definition(r),
        _ => constructor_id(left).is_some_and(|id| Some(id) == constructor_id(right)),
    }
}

fn match_signature_fields<'src>(
    query: &[Spanned<Patt<'src>>],
    declared: &[Spanned<Patt<'src>>],
    env: &Env<'src>,
    scope: &Env<'src>,
) -> Result<bool, Diagnostic> {
    let Some(fields) = align_fields(query, declared.len()) else {
        return Ok(false);
    };

    for (q, i) in fields {
        if !match_signature(&q.value, &declared[i].value, env, scope)? {
            return Ok(false);
        }
    }

    Ok(true)
}

fn match_closure_signature<'src>(
    query: &[Spanned<Patt<'src>>],
    closure: &Closure<'src>,
    env: &Env<'src>,
) -> Result<bool, Diagnostic> {
    let params = &closure.definition().params;
    let Some(fields) = align_fields(query, params.len()) else {
        return Ok(false);
    };

    let mut scope = closure.group.outer_env.clone();
    insert_recursive_bindings(&mut scope, &closure.group);

    let mut start = 0;
    for (q, i) in fields {
        for param in &params[start..i] {
            param.value.visit_binders(&mut |binder| {
                scope.remove_mut(binder.name);
            });
        }

        if !match_signature(&q.value, &params[i].value, env, &scope)? {
            return Ok(false);
        }

        start = i;
    }

    Ok(true)
}

fn match_signature<'src>(
    query: &Patt<'src>,
    declared: &Patt<'src>,
    env: &Env<'src>,
    scope: &Env<'src>,
) -> Result<bool, Diagnostic> {
    let paths_match = |q: &PattPath<'src>,
                       d: &PattPath<'src>,
                       compare: fn(&Value<'src>, &Value<'src>) -> Result<bool, Diagnostic>|
     -> Result<bool, Diagnostic> {
        let Some(q) = resolve_path(q, env)? else {
            return Ok(false);
        };
        let Some(d) = resolve_path(d, scope)? else {
            return Ok(false);
        };
        compare(&q, &d)
    };
    let constructor_matches = |q: &Value<'src>, d: &Value<'src>| Ok(same_constructor(q, d));
    let members_match = |q: &Option<MemberPatts<'src>>,
                         d: &Option<MemberPatts<'src>>|
     -> Result<bool, Diagnostic> {
        let Some(q) = q else { return Ok(true) };

        let fields = d.as_ref().map_or(&[][..], |d| d.fields.as_slice());
        if !q.rest && (d.as_ref().is_none_or(|d| d.rest) || q.fields.len() != fields.len()) {
            return Ok(false);
        }

        for (name, patt) in &q.fields {
            let Some((_, decl)) = fields.iter().find(|(other, _)| name == other) else {
                return Ok(false);
            };
            if !match_signature(&patt.value, &decl.value, env, scope)? {
                return Ok(false);
            }
        }

        Ok(true)
    };

    Ok(match (query, declared) {
        (Patt::Wildcard, _) => true,
        (_, Patt::Alias(alias)) => match_signature(query, &alias.patt.value, env, scope)?,
        (Patt::Or(alts), _) => {
            for p in alts {
                if match_signature(&p.value, declared, env, scope)? {
                    return Ok(true);
                }
            }
            false
        }
        (Patt::Lit(q), Patt::Lit(d)) => q == d,
        (Patt::Str(q), Patt::Str(d)) => q == d,
        (Patt::TemplateTag(q), Patt::TemplateTag(d)) => paths_match(q, d, same_template_tag)?,
        (Patt::FnName(q), Patt::FnName(d)) => paths_match(q, d, constructor_matches)?,
        (Patt::FnSignature(q), Patt::FnSignature(d)) | (Patt::Tuple(q), Patt::Tuple(d)) => {
            match_signature_fields(q, d, env, scope)?
        }
        (Patt::Struct(q), Patt::Struct(d)) => {
            let same_ctor = match (&q.path, &d.path) {
                (None, _) => true,
                (Some(q), Some(d)) => paths_match(q, d, constructor_matches)?,
                (Some(_), None) => false,
            };
            same_ctor
                && match_signature_fields(&q.args.value, &d.args.value, env, scope)?
                && members_match(&q.members, &d.members)?
        }
        _ => false,
    })
}

fn match_patt<'src>(
    patt: &Spanned<Patt<'src>>,
    value: &Rc<Value<'src>>,
    env: &Env<'src>,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    match (&patt.value, value.as_ref()) {
        (Patt::Wildcard, _) => Some(Ok(vec![])),
        (Patt::TemplateTag(path), Value::Template(_)) => {
            let matched = resolve_path(path, env)
                .transpose()?
                .and_then(|tag| same_template_tag(&tag, value));
            match matched {
                Ok(true) => Some(Ok(vec![])),
                Ok(false) => None,
                Err(err) => Some(Err(err)),
            }
        }
        (Patt::FnName(path), v) => {
            let constructor = resolve_path(path, env).transpose()?;
            Some(match constructor {
                Ok(ctor) if same_constructor(&ctor, v) => Ok(vec![]),
                Ok(_) => return None,
                Err(err) => Err(err),
            })
        }
        (Patt::FnSignature(query), Value::Template(value)) => {
            let fields = align_fields(query, value.template.params.len())?;
            let scope = value.definition_scope();
            for (q, _) in fields {
                match match_signature(&q.value, &Patt::Wildcard, env, &scope) {
                    Ok(true) => (),
                    Ok(false) => return None,
                    Err(err) => return Some(Err(err)),
                }
            }
            Some(Ok(vec![]))
        }
        (Patt::FnSignature(query), Value::Closure(closure)) => {
            match match_closure_signature(query, closure, env) {
                Ok(true) => Some(Ok(vec![])),
                Ok(false) => None,
                Err(err) => Some(Err(err)),
            }
        }
        (Patt::Lit(p), v) if p == v => Some(Ok(vec![])),
        (Patt::Str(text), Value::Struct(applied))
            if definition_id(builtin::str::literal::CTOR, env)? == applied.ctor
                && builtin::str::contents(applied) == Some(text.as_str()) =>
        {
            Some(Ok(vec![]))
        }
        (Patt::Var(binder), _) => Some(
            validated_binding(*binder, Rc::clone(value), patt.span).map(|binding| vec![binding]),
        ),
        (Patt::Or(alternatives), _) => alternatives
            .iter()
            .find_map(|alternative| match_patt(alternative, value, env)),
        (Patt::Alias(AliasPatt { binder, patt }), _) => {
            let matched = match_patt(patt, value, env)?;
            Some(
                validated_binding(binder.value, Rc::clone(value), binder.span).and_then(|alias| {
                    let mut bindings = vec![alias];
                    bindings.extend(matched?);
                    Ok(bindings)
                }),
            )
        }
        (Patt::Tuple(patterns), Value::Struct(applied))
            if definition_id(builtin::tuple::literal::CTOR, env)? == applied.ctor =>
        {
            match_fields(patterns, builtin::tuple::contents(applied)?, |v| v, env)
        }
        (Patt::Tuple(patterns), Value::Prim(Prim::Unit)) => match_fields(patterns, &[], |v| v, env),
        (Patt::Struct(patt), _) => {
            let callee = if let Some(path) = &patt.path {
                match resolve_path(path, env) {
                    Ok(value) => Some(value?),
                    Err(err) => return Some(Err(err)),
                }
            } else {
                None
            };

            let applied = match value.as_ref() {
                Value::Struct(s) => Some(s),
                _ => None,
            };

            let args = if let Some(Value::Template(value_def)) = callee.as_deref() {
                if patt.members.is_some() {
                    return None;
                }

                let template = &value_def.template;
                let scope = value_def.definition_scope();
                let bindings = match match_patt(&template.pattern, value, &scope)? {
                    Ok(holes) => holes,
                    Err(err) => return Some(Err(err)),
                };

                let mut holes = scope;
                insert_bindings(&mut holes, bindings);

                if let Some(guard) = &template.guard {
                    match eval_guard(guard, holes.clone()) {
                        Ok(true) => (),
                        Ok(false) => return None,
                        Err(err) => return Some(Err(err)),
                    }
                }

                let ordered: Vec<_> = template.params.iter().map(|name| &holes[name]).collect();
                return match_fields(&patt.args.value, &ordered, |v| *v, env);
            } else {
                let (ctor, args) = match value.as_ref() {
                    Value::Struct(s)
                        if patt.path.is_some() || builtin::tuple::contents(s).is_none() =>
                    {
                        (s.ctor, s.args.as_ref())
                    }
                    Value::Prim(prim) => (DefinitionId::Primitive(prim.prim_type()), &[][..]),
                    _ => return None,
                };

                if let Some(callee) = callee
                    && constructor_id(&callee) != Some(ctor)
                {
                    return None;
                }

                match_fields(&patt.args.value, args, |arg| &arg.value, env)?
            };

            let members = match_members(&patt.members, applied, env)?;

            Some(args.and_then(|mut args| {
                args.extend(members?);
                Ok(args)
            }))
        }
        _ => None,
    }
}

fn eval_guard<'src>(guard: &Spanned<Expr<'src>>, env: Env<'src>) -> Result<bool, Diagnostic> {
    match eval(guard, env)? {
        Value::Prim(Prim::Bool(b)) => Ok(b),
        v => Err(Diagnostic::new(
            guard.span,
            format!("Expected a boolean guard, but got {v}"),
        )),
    }
}

fn validate_operator_arity(name: Option<&str>, arity: usize, span: Span) -> Result<(), Diagnostic> {
    if arity == 2 {
        return Ok(());
    }

    Err(Diagnostic::new(
        span,
        format!(
            "Expected an operator, which is a function with exactly 2 parameters, but {} has {arity}",
            name.map(|n| format!("`{n}`"))
                .unwrap_or_else(|| "<anonymous>".to_string())
        ),
    ))
}

fn require_match<'src>(
    patt: &Spanned<Patt<'src>>,
    value: &Rc<Value<'src>>,
    env: &Env<'src>,
) -> Result<Bindings<'src>, Diagnostic> {
    match_patt(patt, value, env).ok_or_else(|| {
        Diagnostic::new(
            patt.span,
            format!("Pattern {} did not match value {value}", patt.value),
        )
    })?
}

fn validated_binding<'src>(
    binder: Binder<'src>,
    value: Rc<Value<'src>>,
    span: Span,
) -> Result<Binding<'src>, Diagnostic> {
    if binder.fixity.is_some() {
        let Some(arity) = value.arity() else {
            return Err(Diagnostic::new(
                span,
                format!(
                    "Expected an operator, which is a function with exactly 2 parameters, but got {value}"
                ),
            ));
        };

        validate_operator_arity(Some(binder.name), arity, span)?;
    }

    Ok(Binding {
        name: binder.name,
        value,
    })
}

fn force<'src>(value: Value<'src>, span: Span) -> Result<Value<'src>, Diagnostic> {
    match value {
        Value::Struct(s) if builtin::tuple::contents(&s).is_none() => eval(&s.body, s.applied_env),
        v => Err(Diagnostic::new(
            span,
            format!("Expected a struct, but got {v}"),
        )),
    }
}

/// Construct the same tree that `match_patt` takes apart. Hole arguments
/// have already been evaluated in the caller's scope and checked exactly once.
fn fill_template<'src>(
    part: &Spanned<Patt<'src>>,
    holes: &Env<'src>,
    env: &Env<'src>,
) -> Result<Value<'src>, Diagnostic> {
    Ok(match &part.value {
        Patt::Var(binder) => {
            let value = &holes[&binder.name];
            validated_binding(*binder, Rc::clone(value), part.span)?;
            value.as_ref().clone()
        }
        Patt::Alias(alias) => {
            let value = &holes[&alias.binder.value.name];
            require_match(part, value, env)?;
            value.as_ref().clone()
        }
        Patt::Lit(v) => v.clone(),
        Patt::FnName(path) => {
            let constructor = resolve_path(path, env)?.ok_or_else(|| {
                Diagnostic::new(part.span, format!("Constructor `{path}` not found"))
            })?;
            if !matches!(constructor.as_ref(), Value::Template(_))
                && constructor_id(&constructor).is_none()
            {
                return Err(Diagnostic::new(
                    part.span,
                    format!("`{path}` is not a constructor"),
                ));
            }
            constructor.as_ref().clone()
        }
        Patt::Str(text) => builtin::str::literal::create(Rc::clone(text), env, part.span)?,
        Patt::Tuple(parts) => {
            let values = parts
                .iter()
                .map(|p| fill_template(p, holes, env).map(Rc::new))
                .collect::<Result<_, _>>()?;

            builtin::tuple::literal::create(values, env, part.span)?
        }
        Patt::Struct(StructPatt {
            path: Some(path),
            args,
            ..
        }) => {
            let callee = resolve_path(path, env)?.ok_or_else(|| {
                Diagnostic::new(part.span, format!("Constructor `{path}` not found"))
            })?;

            apply_function(
                &callee,
                args.value.iter(),
                |p| fill_template(p, holes, env).map(|v| (Rc::new(v), Some(p.span))),
                CallOrigin::Ordinary,
                part.span,
                part.span,
            )?
        }
        _ => unreachable!("non-constructible template"),
    })
}

fn apply_function<'src, T>(
    callee: &Value<'src>,
    args: impl ExactSizeIterator<Item = T>,
    mut evaluate: impl FnMut(T) -> Result<(Rc<Value<'src>>, Option<Span>), Diagnostic>,
    origin: CallOrigin,
    call_span: Span,
    callee_span: Span,
) -> Result<Value<'src>, Diagnostic> {
    if origin == CallOrigin::Infix {
        let arity = callee.arity().ok_or_else(|| {
            Diagnostic::new(
                callee_span,
                format!("Expected an operator, but got {callee}"),
            )
        })?;

        let name = match callee {
            Value::Closure(c) => c.name,
            _ => None,
        };

        validate_operator_arity(name, arity, callee_span)?;
    }

    match callee {
        Value::Closure(closure) => Ok(Value::Struct(prepare_closure_call(
            closure,
            args,
            evaluate,
            call_span,
            callee_span,
        )?)),
        Value::Template(value_def) => {
            let template = &value_def.template;
            if !template.constructible {
                return Err(Diagnostic::new(
                    call_span,
                    "Cannot construct a value with a match-only template",
                ));
            }
            if args.len() != template.params.len() {
                return Err(Diagnostic::new(
                    call_span,
                    format!(
                        "Expected {} arguments for template, but got {}",
                        template.params.len(),
                        args.len()
                    ),
                ));
            }

            let scope = value_def.definition_scope();
            let mut holes = scope.clone();
            for (name, arg) in template.params.iter().zip(args) {
                holes.insert_mut(*name, evaluate(arg)?.0);
            }

            let value = fill_template(&template.pattern, &holes, &scope)?;
            if let Some(guard) = &template.guard
                && !eval_guard(guard, holes)?
            {
                return Err(Diagnostic::new(guard.span, "Template guard was false")
                    .with_related(call_span, "Construction attempted here"));
            }
            Ok(value)
        }
        Value::Struct(applied) if builtin::tuple::contents(applied).is_none() => {
            Err(Diagnostic::new(
                call_span,
                format!("Expected a function, but got {callee}. Use `.` to evaluate it"),
            ))
        }
        _ => Err(Diagnostic::new(
            call_span,
            format!("Expected a function, but got {callee}"),
        )),
    }
}

/// Matches the initializer in the old environment, installing bindings only on success.
pub fn bind<'src>(
    patt: &Spanned<Patt<'src>>,
    expr: &Spanned<Expr<'src>>,
    env: &mut Env<'src>,
) -> Result<(), Diagnostic> {
    let Patt::Var(binder) = patt.value else {
        let value = Rc::new(eval(expr, env.clone())?);
        let bindings = require_match(patt, &value, env)
            .map_err(|error| error.with_related(expr.span, "Initializer supplied here"))?;

        insert_bindings(env, bindings);
        return Ok(());
    };

    // A simple name can introduce a recursive function definition or a named alias.
    let v = match &expr.value {
        Expr::Fn(FnExpr { params, body }) => Value::Closure(Closure {
            name: Some(binder.name),
            group: Rc::new(RecursionGroup {
                outer_env: env.clone(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    rec_name: Some(binder.name),
                    id: DefinitionId::Source(params.span),
                    params: params.value.clone(),
                    body: Rc::clone(body),
                }]),
            }),
            closure_index: 0,
        }),
        _ => {
            let mut v = eval(expr, env.clone())?;
            // An alias changes the display and struct name, not the scope.
            if let Value::Closure(closure) = &mut v {
                closure.name = Some(binder.name);
            }
            v
        }
    };

    let binding = validated_binding(binder, Rc::new(v), patt.span)
        .map_err(|error| error.with_related(expr.span, "Initializer supplied here"))?;

    env.insert_mut(binding.name, binding.value);
    Ok(())
}

/// Validates all definitions before installing any recursive bindings.
pub fn bind_rec_group<'src>(
    bindings: &[RecBinding<'src, Expr<'src>>],
    env: &mut Env<'src>,
) -> Result<(), Diagnostic> {
    let mut closures = Vec::new();
    let mut templates = Vec::new();
    for binding in bindings {
        let Binder { name, fixity } = binding.binder.value;
        match &binding.init.value {
            Expr::Fn(FnExpr { params, body }) => {
                if fixity.is_some() {
                    validate_operator_arity(Some(name), params.value.len(), params.span)?;
                }
                closures.push(ClosureDef {
                    rec_name: Some(name),
                    id: DefinitionId::Source(params.span),
                    params: params.value.clone(),
                    body: Rc::clone(body),
                });
            }
            Expr::Template(template) => {
                if fixity.is_some() {
                    validate_operator_arity(Some(name), template.params.len(), binding.init.span)?;
                }
                templates.push(TemplateDef {
                    name,
                    template: Rc::clone(template),
                });
            }
            _ => unreachable!("recursive initializer must be a function or template"),
        }
    }

    let group = Rc::new(RecursionGroup {
        outer_env: env.clone(),
        closures: closures.into_boxed_slice(),
        templates: templates.into_boxed_slice(),
    });

    insert_recursive_bindings(env, &group);
    Ok(())
}

pub fn apply_nullary_closure<'src>(
    closure: &Closure<'src>,
    span: Span,
) -> Result<Struct<'src>, Diagnostic> {
    prepare_closure_call(closure, std::iter::empty(), Ok, span, span)
}

/// The equivalent of `f(arg).` for a native caller with an evaluated argument.
pub fn eval_unary_function<'src>(
    function: &Value<'src>,
    arg: Rc<Value<'src>>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    let applied = apply_function(
        function,
        std::iter::once(arg),
        |arg| Ok((arg, None)),
        CallOrigin::Ordinary,
        span,
        span,
    )?;

    force(applied, span)
}

pub fn eval_field<'src>(
    applied: &Struct<'src>,
    field: Spanned<&'src str>,
) -> Result<Value<'src>, Diagnostic> {
    lookup_field(applied, field.value)?
        .map(|value| value.as_ref().clone())
        .ok_or_else(|| {
            Diagnostic::new(field.span, format!("Struct has no field `{}`", field.value))
        })
}

/// Evaluates the expression in the given environment and returns the resulting value.
pub fn eval<'src>(expr: &Spanned<Expr<'src>>, env: Env<'src>) -> Result<Value<'src>, Diagnostic> {
    Ok(match &expr.value {
        Expr::Err => unreachable!(), // Valid AST does not contain Expr::Err
        Expr::Lit(v) => v.clone(),
        Expr::Template(template) => Value::Template(TemplateValue {
            template: Rc::clone(template),
            scope: TemplateScope::Captured(env),
        }),
        Expr::Str(text) => builtin::str::literal::create(Rc::clone(text), &env, expr.span)?,
        Expr::Var(x) => env
            .get(*x)
            .map(|v| v.as_ref().clone())
            .ok_or_else(|| Diagnostic::new(expr.span, format!("Variable `{x}` not found")))?,
        Expr::Tuple(elements) => {
            let elements = elements
                .iter()
                .map(|element| eval(element, env.clone()).map(Rc::new))
                .collect::<Result<_, _>>()?;
            builtin::tuple::literal::create(elements, &env, expr.span)?
        }
        Expr::Call(Call {
            callee,
            args,
            origin,
        }) => apply_function(
            &eval(callee, env.clone())?,
            args.value.iter(),
            |arg| eval(arg, env.clone()).map(|value| (Rc::new(value), Some(arg.span))),
            *origin,
            expr.span,
            callee.span,
        )?,
        Expr::Eval(Eval { operand, field }) => match eval(operand, env)? {
            Value::Prim(receiver) if let Some(field) = field => {
                builtin::eval_primitive_field(receiver, *field)?
            }
            Value::Struct(applied) if let Some(field) = field => eval_field(&applied, *field)?,
            v => force(v, expr.span)?,
        },
        Expr::Fn(FnExpr { params, body }) => Value::Closure(Closure {
            name: None,
            group: Rc::new(RecursionGroup {
                outer_env: env,
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    rec_name: None,
                    id: DefinitionId::Source(params.span),
                    params: params.value.clone(),
                    body: Rc::clone(body),
                }]),
            }),
            closure_index: 0,
        }),
        Expr::If(If {
            condition,
            then_branch,
            else_branch,
        }) => {
            let v = eval(condition, env.clone())?;
            let Value::Prim(Prim::Bool(b)) = v else {
                return Err(Diagnostic::new(
                    condition.span,
                    format!("Expected a boolean condition, but got {v}"),
                ));
            };

            let branch = if b { then_branch } else { else_branch };
            eval(branch, env)?
        }
        Expr::Case(Case { scrutinee, arms }) => {
            let v = Rc::new(eval(scrutinee, env.clone())?);

            for CaseArm { patt, guard, body } in &arms.value {
                let Some(bindings) = match_patt(patt, &v, &env) else {
                    continue;
                };

                let bindings = bindings
                    .map_err(|error| error.with_related(scrutinee.span, "Value matched here"))?;

                let mut arm_env = env.clone();
                insert_bindings(&mut arm_env, bindings);
                if let Some(guard) = guard
                    && !eval_guard(guard, arm_env.clone())?
                {
                    continue;
                }
                return eval(body, arm_env);
            }

            return Err(Diagnostic::new(
                expr.span,
                format!("No pattern matched for value {v}"),
            ));
        }
        Expr::Let(Let { patt, init, body }) => {
            let mut new_env = env;
            bind(patt, init, &mut new_env)?;
            eval(body, new_env)?
        }
        Expr::LetRec(LetRec { bindings, body }) => {
            let mut new_env = env;
            bind_rec_group(bindings, &mut new_env)?;
            eval(body, new_env)?
        }
        Expr::Scope(body) => eval(body, env)?,
        Expr::Builtin(f) => f(expr, &env)?,
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lang::tests::ops_env;

    fn spanned<T: Clone>(value: T) -> Spanned<T> {
        Spanned::new(value, 0..0)
    }

    fn env_from<'src>(bindings: impl IntoIterator<Item = (&'src str, Value<'src>)>) -> Env<'src> {
        let mut env = Env::new();
        insert_bindings(
            &mut env,
            bindings.into_iter().map(|(name, value)| Binding {
                name,
                value: Rc::new(value),
            }),
        );
        env
    }

    fn assert_eval<'src>(expr: Spanned<Expr<'src>>, env: Env<'src>, expected: Value<'src>) {
        let value = match eval(&expr, env) {
            Ok(value) => value,
            Err(e) => panic!("{}", e.message),
        };

        assert_eq!(value, expected);
    }

    fn int<'src>(value: i64) -> Spanned<Expr<'src>> {
        spanned(Expr::Lit(Value::Prim(Prim::Int(value))))
    }

    fn var(name: &str) -> Spanned<Expr<'_>> {
        spanned(Expr::Var(name))
    }

    fn function<'src>(params: Vec<&'src str>, body: Spanned<Expr<'src>>) -> Spanned<Expr<'src>> {
        spanned(Expr::Fn(FnExpr {
            params: spanned(params.into_iter().map(Into::into).collect()),
            body: Rc::new(body),
        }))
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

    fn binding<'src>(
        name: &'src str,
        assign: Spanned<Expr<'src>>,
        body: Spanned<Expr<'src>>,
    ) -> Spanned<Expr<'src>> {
        spanned(Expr::Let(Let {
            patt: Box::new(spanned(Patt::Var(name.into()))),
            init: Box::new(assign),
            body: Box::new(body),
        }))
    }

    fn op<'src>(
        left: Spanned<Expr<'src>>,
        name: &'src str,
        right: Spanned<Expr<'src>>,
    ) -> Spanned<Expr<'src>> {
        let call = spanned(Expr::Call(Call {
            origin: CallOrigin::Infix,
            callee: Box::new(var(name)),
            args: spanned(vec![left, right]),
        }));
        spanned(Expr::Eval(Eval::new(call, None)))
    }

    fn case<'src>(
        value: Spanned<Expr<'src>>,
        arms: Vec<(Spanned<Patt<'src>>, Spanned<Expr<'src>>)>,
    ) -> Spanned<Expr<'src>> {
        spanned(Expr::Case(Case {
            scrutinee: Box::new(value),
            arms: spanned(
                arms.into_iter()
                    .map(|(patt, body)| CaseArm {
                        patt,
                        guard: None,
                        body: Box::new(body),
                    })
                    .collect(),
            ),
        }))
    }

    fn pattern_env<'src>() -> Env<'src> {
        let mut env = ops_env();
        for (index, (name, params)) in [
            ("empty", vec![]),
            ("box", vec!["x"]),
            ("wrap", vec!["x"]),
            ("pair", vec!["x", "y"]),
            ("inner", vec!["x"]),
            ("outer", vec!["tag", "item"]),
        ]
        .into_iter()
        .enumerate()
        {
            let mut expr = function(params, spanned(Expr::Lit(Value::Prim(Prim::Unit))));
            let Expr::Fn(f) = &mut expr.value else {
                unreachable!()
            };
            f.params.span = (index..index + 1).into();
            bind(&spanned(Patt::Var(name.into())), &expr, &mut env).unwrap();
        }
        env
    }

    fn struct_value<'src>(name: &'src str, args: Vec<(&'src str, Value<'src>)>) -> Value<'src> {
        let args = args
            .into_iter()
            .map(|(_, value)| spanned(Expr::Lit(value)))
            .collect();
        eval(&call(var(name), args), pattern_env()).unwrap()
    }

    fn struct_pattern<'src>(
        name: &'src str,
        args: Vec<Spanned<Patt<'src>>>,
    ) -> Spanned<Patt<'src>> {
        spanned(Patt::Struct(StructPatt {
            members: None,
            path: Some(name.into()),
            args: spanned(args),
        }))
    }

    #[test]
    fn test_lit() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
        ]);

        // 42
        let expr = int(43);

        assert_eval(expr, env, Value::Prim(Prim::Int(43)));
    }

    #[test]
    fn test_var() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
        ]);

        // x
        let expr = spanned(Expr::Var("x"));

        assert_eval(expr, env, Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_bind_preserves_previous_binding_when_expression_fails() {
        let mut env = env_from([("x", Value::Prim(Prim::Int(42)))]);

        assert!(bind(&spanned(Patt::Var("x".into())), &var("missing"), &mut env).is_err());
        assert_eval(var("x"), env, Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_call_then_eval() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
            (
                "id",
                Value::Closure(Closure {
                    name: Some("id"),
                    group: Rc::new(RecursionGroup {
                        outer_env: Default::default(),
                        templates: Box::default(),
                        closures: Box::new([ClosureDef {
                            id: DefinitionId::Source((0..0).into()),
                            rec_name: None,
                            params: vec!["y".into()],
                            body: Rc::new(spanned(Expr::Var("y"))),
                        }]),
                    }),
                    closure_index: 0,
                }),
            ),
        ]);

        // id(x).
        let expr = evaluate(call(var("id"), vec![var("x")]));

        assert_eval(expr, env, Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_call_closure() {
        let body = Rc::new(Spanned::new(Expr::Var("y"), 8..9));
        let id = Value::Closure(Closure {
            name: Some("id"),
            group: Rc::new(RecursionGroup {
                outer_env: Default::default(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: Some("id"),
                    params: vec!["y".into()],
                    body: Rc::clone(&body),
                }]),
            }),
            closure_index: 0,
        });
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
            ("id", id.clone()),
        ]);

        // id(x)
        let expr = call(var("id"), vec![var("x")]);

        let value = eval(&expr, env).unwrap();
        assert_eq!(
            value,
            Value::Struct(Struct {
                ctor: DefinitionId::Source((0..0).into()),
                name: Some("id"),
                body: Rc::clone(&body),
                args: Rc::from([StructArg {
                    name: Some("y"),
                    value: Rc::new(Value::Prim(Prim::Int(42)))
                }]),
                applied_env: env_from([("id", id), ("y", Value::Prim(Prim::Int(42)))]),
                initial_fields: Rc::from(["y"]),
            }),
        );
        let Value::Struct(Struct {
            body: applied_body,
            args,
            applied_env,
            ..
        }) = value
        else {
            panic!("expected a struct");
        };
        assert!(Rc::ptr_eq(&applied_body, &body));
        assert!(Rc::ptr_eq(&args[0].value, applied_env.get("y").unwrap()));
    }

    #[test]
    fn test_eval_struct() {
        let x_arg = Rc::new(Value::Prim(Prim::Int(43)));
        let applied_env =
            env_from([("y", Value::Prim(Prim::Float(3.14)))]).insert("x", Rc::clone(&x_arg));
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
            (
                "x_struct",
                Value::Struct(Struct {
                    ctor: DefinitionId::Source((0..0).into()),
                    name: Some("x_struct"),
                    body: Rc::new(var("x")),
                    args: Rc::from([StructArg {
                        name: Some("x"),
                        value: x_arg,
                    }]),
                    applied_env,
                    initial_fields: Rc::from(["x"]),
                }),
            ),
        ]);

        // x_struct.
        let expr = evaluate(var("x_struct"));

        assert_eval(expr, env, Value::Prim(Prim::Int(43)));
    }

    #[test]
    fn test_fn() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
        ]);

        // fn(y) { y }
        let expr = function(vec!["y"], var("y"));

        assert_eval(
            expr,
            env.clone(),
            Value::Closure(Closure {
                name: None,
                group: Rc::new(RecursionGroup {
                    outer_env: env,
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        id: DefinitionId::Source((0..0).into()),
                        rec_name: None,
                        params: vec!["y".into()],
                        body: Rc::new(spanned(Expr::Var("y"))),
                    }]),
                }),
                closure_index: 0,
            }),
        );
    }

    #[test]
    fn test_closures_share_snapshot_until_shadowing() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(1))),
            ("y", Value::Prim(Prim::Int(2))),
        ]);
        let function = function(vec![], var("x"));
        let Value::Closure(first) = eval(&function, env.clone()).unwrap() else {
            panic!("expected a closure");
        };
        let Value::Closure(second) = eval(&function, env.clone()).unwrap() else {
            panic!("expected a closure");
        };
        assert!(Rc::ptr_eq(
            &first.definition().body,
            &second.definition().body
        ));
        let first = &first.group.outer_env;
        assert!(first.ptr_eq(&env));
        assert!(second.group.outer_env.ptr_eq(first));

        let shadow = binding("x", int(42), function);
        let Value::Closure(shadowed) = eval(&shadow, env.clone()).unwrap() else {
            panic!("expected a closure");
        };
        let shadowed = &shadowed.group.outer_env;
        assert!(!shadowed.ptr_eq(first));
        assert_eq!(first.get("x").unwrap().as_ref(), &Value::Prim(Prim::Int(1)));
        assert_eq!(
            shadowed.get("x").unwrap().as_ref(),
            &Value::Prim(Prim::Int(42))
        );
        assert!(Rc::ptr_eq(
            first.get("y").unwrap(),
            shadowed.get("y").unwrap()
        ));
    }

    #[test]
    fn test_struct_reuses_applied_snapshot_and_shares_args() {
        let make = function(vec!["x"], function(vec![], var("x")));
        let expr = call(make, vec![int(42)]);
        let value = eval(&expr, Env::new()).unwrap();
        let Value::Struct(Struct {
            args, applied_env, ..
        }) = &value
        else {
            panic!("expected a struct");
        };
        assert!(Rc::ptr_eq(&args[0].value, applied_env.get("x").unwrap()));

        let env = env_from([("value", value.clone())]);
        let force = evaluate(var("value"));
        for _ in 0..2 {
            let Value::Closure(closure) = eval(&force, env.clone()).unwrap() else {
                panic!("expected a closure");
            };
            assert!(closure.group.outer_env.ptr_eq(applied_env));
        }
    }

    #[test]
    fn test_case() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
        ]);

        // case x {
        //     42 => y
        //     _ => x
        // }
        let expr = case(
            var("x"),
            vec![
                (spanned(Patt::Lit(Value::Prim(Prim::Int(42)))), var("y")),
                (spanned(Patt::Wildcard), var("x")),
            ],
        );

        assert_eval(expr, env, Value::Prim(Prim::Float(3.14)));
    }

    #[test]
    fn test_op() {
        let mut env = ops_env();
        insert_bindings(
            &mut env,
            [
                Binding {
                    name: "x",
                    value: Rc::new(Value::Prim(Prim::Int(42))),
                },
                Binding {
                    name: "y",
                    value: Rc::new(Value::Prim(Prim::Int(3))),
                },
            ],
        );

        // x + y
        let expr = op(var("x"), "+", var("y"));

        assert_eval(expr, env, Value::Prim(Prim::Int(42 + 3)));
    }

    #[test]
    fn test_op_ident() {
        let mut env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Int(3))),
        ]);
        env.insert_mut("add", ops_env().get("+").unwrap().clone());

        // x add y
        let expr = op(var("x"), "add", var("y"));

        assert_eval(expr, env, Value::Prim(Prim::Int(42 + 3)));
    }

    #[test]
    fn test_let_fn() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
        ]);

        // let id = fn(y) { y } id
        let expr = binding("id", function(vec!["y"], var("y")), var("id"));

        assert_eval(
            expr,
            env.clone(),
            Value::Closure(Closure {
                name: Some("id"),
                group: Rc::new(RecursionGroup {
                    outer_env: env,
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        id: DefinitionId::Source((0..0).into()),
                        rec_name: Some("id"),
                        params: vec!["y".into()],
                        body: Rc::new(spanned(Expr::Var("y"))),
                    }]),
                }),
                closure_index: 0,
            }),
        );
    }

    #[test]
    fn test_let() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
        ]);

        // let z = x z
        let expr = binding("z", var("x"), var("z"));

        assert_eval(expr, env, Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_operator_call() {
        let mut env = ops_env();
        insert_bindings(
            &mut env,
            [
                Binding {
                    name: "x",
                    value: Rc::new(Value::Prim(Prim::Int(42))),
                },
                Binding {
                    name: "y",
                    value: Rc::new(Value::Prim(Prim::Int(3))),
                },
            ],
        );

        // +(x, y).
        let expr = evaluate(call(var("+"), vec![var("x"), var("y")]));

        assert_eval(expr, env, Value::Prim(Prim::Int(45)));
    }

    #[test]
    fn test_returned_closure_retains_parameter() {
        let make = function(vec!["x"], function(vec![], var("x")));
        let expr = binding(
            "make",
            make,
            binding(
                "f",
                evaluate(call(var("make"), vec![int(42)])),
                evaluate(call(var("f"), vec![])),
            ),
        );
        assert_eval(expr, Env::new(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_block_closure_retains_shadowed_binding() {
        let expr = binding(
            "x",
            int(0),
            binding(
                "f",
                binding("x", int(42), function(vec![], var("x"))),
                binding("padding", int(99), evaluate(call(var("f"), vec![]))),
            ),
        );
        assert_eval(expr, Env::new(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_separate_calls_retain_separate_environments() {
        let make = function(vec!["x"], function(vec![], var("x")));
        let expr = binding(
            "make",
            make,
            binding(
                "first",
                evaluate(call(var("make"), vec![int(20)])),
                binding(
                    "second",
                    evaluate(call(var("make"), vec![int(22)])),
                    op(
                        evaluate(call(var("first"), vec![])),
                        "+",
                        evaluate(call(var("second"), vec![])),
                    ),
                ),
            ),
        );
        assert_eval(expr, ops_env(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_escaped_struct_retains_parameter() {
        let make = function(
            vec!["x"],
            binding("get", function(vec![], var("x")), call(var("get"), vec![])),
        );
        let expr = binding(
            "make",
            make,
            binding(
                "value",
                evaluate(call(var("make"), vec![int(42)])),
                evaluate(var("value")),
            ),
        );
        assert_eval(expr, Env::new(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_block_struct_retains_shadowed_binding() {
        let value = binding(
            "x",
            int(42),
            binding("get", function(vec![], var("x")), call(var("get"), vec![])),
        );
        let expr = binding(
            "x",
            int(0),
            binding(
                "value",
                value,
                binding("padding", int(99), evaluate(var("value"))),
            ),
        );
        assert_eval(expr, Env::new(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_caller_bindings_do_not_replace_lexical_bindings() {
        let closure = Value::Closure(Closure {
            name: Some("f"),
            group: Rc::new(RecursionGroup {
                outer_env: env_from([("x", Value::Prim(Prim::Int(42)))]),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec![],
                    body: Rc::new(var("x")),
                }]),
            }),
            closure_index: 0,
        });
        let expr = evaluate(call(var("f"), vec![]));
        assert_eval(
            expr,
            env_from([("f", closure), ("x", Value::Prim(Prim::Int(99)))]),
            Value::Prim(Prim::Int(42)),
        );
    }

    #[test]
    fn test_parameters_shadow_captured_bindings() {
        let closure = Value::Closure(Closure {
            name: Some("make"),
            group: Rc::new(RecursionGroup {
                outer_env: env_from([("x", Value::Prim(Prim::Int(99)))]),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec!["x".into()],
                    body: Rc::new(function(vec![], var("x"))),
                }]),
            }),
            closure_index: 0,
        });
        let expr = binding(
            "f",
            evaluate(call(var("make"), vec![int(42)])),
            evaluate(call(var("f"), vec![])),
        );
        assert_eval(
            expr,
            env_from([("make", closure)]),
            Value::Prim(Prim::Int(42)),
        );
    }

    #[test]
    fn test_returned_operator_retains_lexical_environment() {
        let expr = binding(
            "op",
            binding(
                "x",
                int(40),
                function(
                    vec!["a", "b"],
                    op(var("x"), "+", op(var("a"), "+", var("b"))),
                ),
            ),
            op(int(1), "op", int(1)),
        );
        assert_eval(expr, ops_env(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_returned_closure_retains_pattern_bindings() {
        let value = struct_value("wrap", vec![("x", Value::Prim(Prim::Int(42)))]);
        let expr = binding(
            "f",
            case(
                spanned(Expr::Lit(value)),
                vec![(
                    struct_pattern("wrap", vec![spanned(Patt::Var("x".into()))]),
                    function(vec![], var("x")),
                )],
            ),
            evaluate(call(var("f"), vec![])),
        );
        assert_eval(expr, pattern_env(), Value::Prim(Prim::Int(42)));
    }

    fn factorial<'src>() -> Spanned<Expr<'src>> {
        function(
            vec!["n"],
            case(
                var("n"),
                vec![
                    (spanned(Patt::Lit(Value::Prim(Prim::Int(0)))), int(1)),
                    (
                        spanned(Patt::Wildcard),
                        op(
                            var("n"),
                            "*",
                            evaluate(call(var("fact"), vec![op(var("n"), "-", int(1))])),
                        ),
                    ),
                ],
            ),
        )
    }

    #[test]
    fn test_recursive_function_retains_escaped_environment() {
        let sum = function(
            vec!["n"],
            case(
                var("n"),
                vec![
                    (spanned(Patt::Lit(Value::Prim(Prim::Int(0)))), var("base")),
                    (
                        spanned(Patt::Wildcard),
                        op(
                            var("n"),
                            "+",
                            evaluate(call(var("sum"), vec![op(var("n"), "-", int(1))])),
                        ),
                    ),
                ],
            ),
        );
        let make = function(vec!["base"], binding("sum", sum, var("sum")));
        let expr = binding(
            "make",
            make,
            binding(
                "sum",
                evaluate(call(var("make"), vec![int(27)])),
                evaluate(call(var("sum"), vec![int(5)])),
            ),
        );
        assert_eval(expr, ops_env(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_recursive_alias_keeps_original_recursive_binding() {
        let expr = binding(
            "fact",
            factorial(),
            binding(
                "alias",
                var("fact"),
                binding(
                    "fact",
                    function(vec!["n"], int(0)),
                    evaluate(call(var("alias"), vec![int(5)])),
                ),
            ),
        );
        assert_eval(expr, ops_env(), Value::Prim(Prim::Int(120)));
    }

    #[test]
    fn test_escaped_struct_retains_recursive_binding() {
        let expr = binding(
            "value",
            binding("fact", factorial(), call(var("fact"), vec![int(5)])),
            evaluate(var("value")),
        );
        assert_eval(expr, ops_env(), Value::Prim(Prim::Int(120)));
    }

    #[test]
    fn test_recursive_group_outlives_scope_but_drops_with_last_reference() {
        let body = Rc::new(call(var("second"), vec![]));
        let bindings = [
            RecBinding {
                binder: spanned("first".into()),
                init: spanned(Expr::Fn(FnExpr {
                    params: spanned(vec![]),
                    body: Rc::clone(&body),
                })),
            },
            RecBinding {
                binder: spanned("second".into()),
                init: spanned(Expr::Template(Rc::new(Template {
                    pattern: spanned(Patt::Lit(Value::Prim(Prim::Int(42)))),
                    params: vec![],
                    constructible: true,
                    guard: Some(Box::new(var("base"))),
                }))),
            },
        ];
        let mut env = env_from([("base", Value::Prim(Prim::Bool(true)))]);
        bind_rec_group(&bindings, &mut env).unwrap();
        let Value::Closure(first) = env.get("first").unwrap().as_ref() else {
            panic!("expected a recursive closure");
        };
        let Value::Template(TemplateValue {
            scope: TemplateScope::Recursive(second_group),
            ..
        }) = env.get("second").unwrap().as_ref()
        else {
            panic!("expected a recursive template");
        };
        assert!(Rc::ptr_eq(&first.group, second_group));
        assert!(Rc::ptr_eq(&first.definition().body, &body));
        assert!(first.group.outer_env.get("first").is_none());
        assert!(first.group.outer_env.get("second").is_none());
        let group = Rc::downgrade(&first.group);

        let deferred = eval(&call(var("first"), vec![]), env).unwrap();
        assert!(group.upgrade().is_some());
        assert_eval(
            evaluate(var("deferred")),
            env_from([("deferred", deferred)]),
            Value::Prim(Prim::Int(42)),
        );
        assert!(group.upgrade().is_none());
    }

    #[test]
    fn test_parameters_shadow_recursive_binding() {
        let expr = binding(
            "f",
            function(vec!["f"], var("f")),
            evaluate(call(var("f"), vec![int(42)])),
        );
        assert_eval(expr, Env::new(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_builtin_alias_evaluates_arguments_in_caller_environment() {
        let expr = binding(
            "add",
            var("+"),
            binding(
                "x",
                int(42),
                evaluate(call(var("add"), vec![var("x"), int(0)])),
            ),
        );
        assert_eval(expr, ops_env(), Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_caller_cannot_supply_missing_lexical_binding() {
        let closure = Value::Closure(Closure {
            name: Some("f"),
            group: Rc::new(RecursionGroup {
                outer_env: Default::default(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec![],
                    body: Rc::new(Spanned::new(Expr::Var("x"), 12..13)),
                }]),
            }),
            closure_index: 0,
        });
        let expr = evaluate(call(var("f"), vec![]));
        assert_eq!(
            eval(
                &expr,
                env_from([("f", closure), ("x", Value::Prim(Prim::Int(42)))])
            ),
            Err(Diagnostic::new((12..13).into(), "Variable `x` not found"))
        );
    }

    #[test]
    fn test_struct_pattern_requires_exact_arg_arity() {
        for (name, args, patterns) in [
            (
                "pair",
                vec![
                    ("x", Value::Prim(Prim::Int(42))),
                    ("y", Value::Prim(Prim::Int(7))),
                ],
                vec![vec![spanned(Patt::Var("a".into()))]],
            ),
            (
                "box",
                vec![("x", Value::Prim(Prim::Int(42)))],
                vec![
                    vec![],
                    vec![
                        spanned(Patt::Var("a".into())),
                        spanned(Patt::Var("b".into())),
                    ],
                ],
            ),
            ("empty", vec![], vec![vec![spanned(Patt::Var("a".into()))]]),
        ] {
            let value = struct_value(name, args);
            for arg_patterns in patterns {
                let pattern = struct_pattern(name, arg_patterns);
                assert_eq!(
                    match_patt(&pattern, &Rc::new(value.clone()), &pattern_env())
                        .transpose()
                        .unwrap(),
                    None
                );
                let expr = case(
                    spanned(Expr::Lit(value.clone())),
                    vec![(pattern, int(1)), (spanned(Patt::Wildcard), int(0))],
                );
                assert_eval(expr, pattern_env(), Value::Prim(Prim::Int(0)));
            }
        }
    }

    #[test]
    fn test_struct_pattern_matches_zero_args() {
        let value = struct_value("empty", vec![]);
        let pattern = struct_pattern("empty", vec![]);
        assert_eq!(
            match_patt(&pattern, &Rc::new(value.clone()), &pattern_env())
                .transpose()
                .unwrap(),
            Some(vec![])
        );
        assert_eval(
            case(spanned(Expr::Lit(value)), vec![(pattern, int(1))]),
            pattern_env(),
            Value::Prim(Prim::Int(1)),
        );
    }

    #[test]
    fn test_struct_pattern_matches_exact_arity_and_binds_args() {
        let value = struct_value(
            "pair",
            vec![
                ("x", Value::Prim(Prim::Int(42))),
                ("y", Value::Prim(Prim::Int(7))),
            ],
        );
        let pattern = struct_pattern(
            "pair",
            vec![
                spanned(Patt::Var("a".into())),
                spanned(Patt::Var("b".into())),
            ],
        );
        let bindings = match_patt(&pattern, &Rc::new(value.clone()), &pattern_env())
            .transpose()
            .unwrap()
            .unwrap();
        assert_eq!(
            bindings,
            vec![
                Binding {
                    name: "a",
                    value: Rc::new(Value::Prim(Prim::Int(42))),
                },
                Binding {
                    name: "b",
                    value: Rc::new(Value::Prim(Prim::Int(7))),
                },
            ]
        );
        let Value::Struct(pair) = &value else {
            panic!("expected a struct");
        };
        for (binding, arg) in bindings.iter().zip(pair.args.iter()) {
            assert!(Rc::ptr_eq(&binding.value, &arg.value));
        }
        assert_eval(
            case(
                spanned(Expr::Lit(value)),
                vec![(pattern, op(var("a"), "-", var("b")))],
            ),
            pattern_env(),
            Value::Prim(Prim::Int(35)),
        );
    }

    #[test]
    fn test_struct_pattern_matches_nested_args_and_binds_values() {
        let value = struct_value(
            "pair",
            vec![
                ("x", Value::Prim(Prim::Int(7))),
                (
                    "y",
                    struct_value("box", vec![("x", Value::Prim(Prim::Int(42)))]),
                ),
            ],
        );
        let pattern = struct_pattern(
            "pair",
            vec![
                spanned(Patt::Var("a".into())),
                struct_pattern("box", vec![spanned(Patt::Var("b".into()))]),
            ],
        );
        assert_eq!(
            match_patt(&pattern, &Rc::new(value.clone()), &pattern_env())
                .transpose()
                .unwrap(),
            Some(vec![
                Binding {
                    name: "a",
                    value: Rc::new(Value::Prim(Prim::Int(7))),
                },
                Binding {
                    name: "b",
                    value: Rc::new(Value::Prim(Prim::Int(42))),
                }
            ])
        );
        assert_eval(
            case(
                spanned(Expr::Lit(value)),
                vec![(pattern, op(var("a"), "+", var("b")))],
            ),
            pattern_env(),
            Value::Prim(Prim::Int(49)),
        );
    }

    #[test]
    fn test_struct_pattern_nested_arity_mismatch_preserves_fallback_bindings() {
        let value = struct_value(
            "outer",
            vec![
                ("tag", Value::Prim(Prim::Int(7))),
                (
                    "item",
                    struct_value("inner", vec![("x", Value::Prim(Prim::Int(42)))]),
                ),
            ],
        );
        for arg_patterns in [
            vec![],
            vec![
                spanned(Patt::Var("a".into())),
                spanned(Patt::Var("b".into())),
            ],
        ] {
            let pattern = struct_pattern(
                "outer",
                vec![
                    spanned(Patt::Var("tag".into())),
                    struct_pattern("inner", arg_patterns),
                ],
            );
            assert_eq!(
                match_patt(&pattern, &Rc::new(value.clone()), &pattern_env())
                    .transpose()
                    .unwrap(),
                None
            );
            let expr = case(
                spanned(Expr::Lit(value.clone())),
                vec![(pattern, int(1)), (spanned(Patt::Wildcard), var("tag"))],
            );
            assert_eval(
                expr,
                pattern_env().insert("tag", Rc::new(Value::Prim(Prim::Int(99)))),
                Value::Prim(Prim::Int(99)),
            );
        }
    }

    #[test]
    fn test_struct_pattern_falls_through_to_matching_arm() {
        let value = struct_value("box", vec![("x", Value::Prim(Prim::Int(42)))]);
        let expr = case(
            spanned(Expr::Lit(value)),
            vec![
                (struct_pattern("box", vec![]), int(0)),
                (
                    struct_pattern(
                        "box",
                        vec![
                            spanned(Patt::Var("a".into())),
                            spanned(Patt::Var("b".into())),
                        ],
                    ),
                    int(1),
                ),
                (
                    struct_pattern("box", vec![spanned(Patt::Lit(Value::Prim(Prim::Int(41))))]),
                    int(2),
                ),
                (
                    struct_pattern("box", vec![spanned(Patt::Var("a".into()))]),
                    var("a"),
                ),
                (spanned(Patt::Wildcard), int(3)),
            ],
        );
        assert_eval(expr, pattern_env(), Value::Prim(Prim::Int(42)));
    }
}
