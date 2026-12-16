use std::ops::Range;

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic};

use super::{
    constructor_id, definition_id, eval_guard, field_scope, insert_bindings,
    insert_recursive_bindings, instance_parts, module_bindings, primitive_fields, public_field,
    resolve_path, same_constructor, same_module,
    template_comparison::{resolve_tag, same_template_tag},
    validated_binding,
};

fn union_constructor<'src>(
    path: &PattPath<'src>,
    span: Span,
    env: &Env<'src>,
) -> Result<Option<DefinitionId<'src>>, Diagnostic> {
    resolve_path(path, env, span)?
        .map(|value| {
            constructor_id(&value).ok_or_else(|| {
                Diagnostic::new(
                    span,
                    format!("`{path}` is not a constructor for a `+` union"),
                )
            })
        })
        .transpose()
}

pub fn require_union_constructor<'src>(
    path: &PattPath<'src>,
    span: Span,
    env: &Env<'src>,
) -> Result<DefinitionId<'src>, Diagnostic> {
    union_constructor(path, span, env)?
        .ok_or_else(|| Diagnostic::new(span, format!("Constructor `{path}` not found")))
}

type UnionBranches<'a, 'src, K> = Vec<(K, &'a Spanned<Patt<'src>>)>;

fn resolve_union<'a, 'src, K: Eq>(
    branches: &'a [Spanned<Patt<'src>>],
    resolve: impl Fn(&'a PattPath<'src>, Span) -> Result<Option<K>, Diagnostic>,
) -> Result<Option<UnionBranches<'a, 'src, K>>, Diagnostic> {
    let mut resolved: UnionBranches<'_, '_, K> = Vec::with_capacity(branches.len());

    for branch in branches {
        let path = branch.value.union_path().expect("checked union branch");
        let Some(key) = resolve(path, branch.span)? else {
            return Ok(None);
        };

        if let Some((_, first)) = resolved.iter().find(|(ctor, _)| *ctor == key) {
            return Err(Diagnostic::new(
                branch.span,
                format!("Duplicate constructor `{path}` in `+` union"),
            )
            .with_related(first.span, "First branch with this constructor"));
        }

        resolved.push((key, branch));
    }

    Ok(Some(resolved))
}

pub fn compare_unions<'a, 'src, K: Eq>(
    left: &'a [Spanned<Patt<'src>>],
    right: &'a [Spanned<Patt<'src>>],
    resolve_left: impl Fn(&'a PattPath<'src>, Span) -> Result<Option<K>, Diagnostic>,
    resolve_right: impl Fn(&'a PattPath<'src>, Span) -> Result<Option<K>, Diagnostic>,
    compare: impl Fn(&Spanned<Patt<'src>>, &Spanned<Patt<'src>>) -> Result<bool, Diagnostic>,
) -> Result<bool, Diagnostic> {
    let Some(left) = resolve_union(left, resolve_left)? else {
        return Ok(false);
    };
    let Some(right) = resolve_union(right, resolve_right)? else {
        return Ok(false);
    };

    if left.len() != right.len() {
        return Ok(false);
    }

    for (ctor, left) in left {
        let Some((_, right)) = right.iter().find(|(key, _)| *key == ctor) else {
            return Ok(false);
        };
        if !compare(left, right)? {
            return Ok(false);
        }
    }

    Ok(true)
}

enum FieldPosition {
    Element(usize),
    Rest(Range<usize>),
}

fn align_sequence<'a, 'src>(
    patterns: &'a [Spanned<Patt<'src>>],
    len: usize,
) -> Option<impl Iterator<Item = (&'a Spanned<Patt<'src>>, FieldPosition)>> {
    let (prefix, rest, suffix) = match patterns.iter().position(|p| p.value.is_rest()) {
        Some(i) if patterns.len() - 1 <= len => {
            (&patterns[..i], Some(&patterns[i]), &patterns[i + 1..])
        }
        None if patterns.len() == len => (patterns, None, &patterns[..0]),
        _ => return None,
    };

    let suffix_start = len - suffix.len();
    let rest = rest
        .filter(|p| matches!(p.value, Patt::Alias(_)))
        .map(|p| (p, FieldPosition::Rest(prefix.len()..suffix_start)));

    Some(
        prefix
            .iter()
            .zip((0..prefix.len()).map(FieldPosition::Element))
            .chain(rest)
            .chain(
                suffix
                    .iter()
                    .zip((suffix_start..len).map(FieldPosition::Element)),
            ),
    )
}

fn align_fields<'a, 'src>(
    patterns: &'a [Spanned<Patt<'src>>],
    len: usize,
) -> Option<impl Iterator<Item = (&'a Spanned<Patt<'src>>, usize)>> {
    Some(
        align_sequence(patterns, len)?.filter_map(|(p, pos)| match pos {
            FieldPosition::Element(i) => Some((p, i)),
            FieldPosition::Rest(_) => None,
        }),
    )
}

fn collect_field_bindings<'src, T>(
    fields: impl Iterator<Item = T>,
    mut match_field: impl FnMut(T) -> Option<Result<Bindings<'src>, Diagnostic>>,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    // A structural mismatch rules out this arm, even if an earlier field
    // would be invalid as an operator. Report errors only for a matched arm.
    let mut bindings = Ok(vec![]);
    for position in fields {
        let field = match_field(position)?;
        bindings = bindings.and_then(|mut bindings| {
            bindings.extend(field?);
            Ok(bindings)
        });
    }
    Some(bindings)
}

fn match_fields<'a, 'src: 'a, T>(
    patterns: &'a [Spanned<Patt<'src>>],
    values: &'a [T],
    value_of: impl Fn(&'a T) -> &'a ValueRef<'src>,
    env: &Env<'src>,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    collect_field_bindings(align_fields(patterns, values.len())?, |(patt, index)| {
        match_patt(patt, value_of(&values[index]), env)
    })
}

fn match_members<'src>(
    members: Option<&MemberPatts<'src>>,
    value: &Value<'src>,
    env: &Env<'src>,
    span: Span,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    let Some(members) = members else {
        return Some(Ok(vec![]));
    };

    if members.fields.is_empty() && members.rest {
        if let Value::Definition(def) = value {
            def.members()?;
        }
        return Some(Ok(vec![]));
    }

    let fields = match value {
        Value::Struct(applied) => field_scope(applied),
        Value::Prim(receiver) => primitive_fields(receiver, env, span),
        Value::Definition(def) => {
            let module = def.members()?.definition();
            module_bindings(&module, span).map(|env| {
                let names = module
                    .exports
                    .keys()
                    .copied()
                    .chain(module.structure().initial_fields.iter().copied())
                    .collect();
                (env.clone(), names)
            })
        }
        _ => return members.fields.is_empty().then(|| Ok(vec![])),
    };
    let scope = match fields {
        Ok(scope) => scope,
        Err(err) => return Some(Err(err)),
    };

    if !members.rest && scope.1.len() != members.fields.len() {
        return None;
    }

    let mut bindings = Ok(vec![]);
    for (name, patt) in &members.fields {
        let matched = match_patt(patt, public_field(&scope, name)?, env)?;
        bindings = bindings.and_then(|mut bindings| {
            bindings.extend(matched?);
            Ok(bindings)
        });
    }

    Some(bindings)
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
        if !match_signature(&q.value, &declared[i].value, env, scope, q.span)? {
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

        if !match_signature(&q.value, &params[i].value, env, &scope, q.span)? {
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
    span: Span,
) -> Result<bool, Diagnostic> {
    match_signature_branch(query, declared, env, scope, span, false)
}

fn match_signature_branch<'src>(
    query: &Patt<'src>,
    declared: &Patt<'src>,
    env: &Env<'src>,
    scope: &Env<'src>,
    span: Span,
    constructor_checked: bool,
) -> Result<bool, Diagnostic> {
    let paths_match = |q: &PattPath<'src>,
                       d: &PattPath<'src>,
                       compare: fn(&Value<'src>, &Value<'src>) -> Result<bool, Diagnostic>|
     -> Result<bool, Diagnostic> {
        let Some(q) = resolve_path(q, env, span)? else {
            return Ok(false);
        };
        let Some(d) = resolve_path(d, scope, span)? else {
            return Ok(false);
        };
        compare(&q, &d)
    };
    let constructor_matches = |q: &Value<'src>, d: &Value<'src>| Ok(same_constructor(q, d));
    let members_match = |q: Option<&MemberPatts<'src>>,
                         d: Option<&MemberPatts<'src>>|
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
            if !match_signature(&patt.value, &decl.value, env, scope, patt.span)? {
                return Ok(false);
            }
        }

        Ok(true)
    };

    Ok(match (query, declared) {
        (Patt::Wildcard, _) => true,
        (_, Patt::Alias(alias)) => match_signature_branch(
            query,
            &alias.patt.value,
            env,
            scope,
            span,
            constructor_checked,
        )?,
        (Patt::Or(alts), _) => {
            for p in alts {
                if match_signature(&p.value, declared, env, scope, p.span)? {
                    return Ok(true);
                }
            }
            false
        }
        (Patt::Union(q), Patt::Union(d)) => compare_unions(
            q,
            d,
            |path, span| union_constructor(path, span, env),
            |path, span| union_constructor(path, span, scope),
            |q, d| match_signature_branch(&q.value, &d.value, env, scope, q.span, true),
        )?,
        (Patt::Lit(q), Patt::Lit(d)) => q == d,
        (Patt::Str(q), Patt::Str(d)) => q == d,
        (Patt::TemplateTag(q), Patt::TemplateTag(d)) => {
            let Some(q) = resolve_tag(q, env, span)? else {
                return Ok(false);
            };
            let Some(d) = resolve_tag(d, scope, span)? else {
                return Ok(false);
            };
            same_template_tag(&q, &d)?
        }
        (Patt::FnName(q), Patt::FnName(d)) => paths_match(q, d, constructor_matches)?,
        (Patt::ModName(q), Patt::ModName(d)) => paths_match(q, d, |q, d| Ok(same_module(q, d)))?,
        (Patt::Members(a, q), Patt::Members(b, d)) => {
            (a == b || *a == MemberTarget::Any) && members_match(Some(q), Some(d))?
        }
        (Patt::Members(MemberTarget::Any, q), Patt::Struct(d)) => {
            members_match(Some(q), d.members.as_ref())?
        }
        (Patt::Members(MemberTarget::Any, q), Patt::FnSignature(_, Some(d))) => {
            members_match(Some(q), Some(d))?
        }
        (Patt::FnSignature(q, qm), Patt::FnSignature(d, dm)) => {
            (qm.is_none() || dm.is_some())
                && match_signature_fields(&q.value, &d.value, env, scope)?
                && members_match(qm.as_ref(), dm.as_ref())?
        }
        (Patt::Tuple(q), Patt::Tuple(d)) | (Patt::Array(q), Patt::Array(d)) => {
            match_signature_fields(q, d, env, scope)?
        }
        (Patt::Struct(q), Patt::Struct(d)) => {
            let same_ctor = constructor_checked
                || match (&q.path, &d.path) {
                    (None, _) => true,
                    (Some(q), Some(d)) => paths_match(q, d, constructor_matches)?,
                    (Some(_), None) => false,
                };
            same_ctor
                && match_signature_fields(&q.args.value, &d.args.value, env, scope)?
                && members_match(q.members.as_ref(), d.members.as_ref())?
        }
        _ => false,
    })
}

pub fn match_patt<'src>(
    patt: &Spanned<Patt<'src>>,
    value: &ValueRef<'src>,
    env: &Env<'src>,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    match_patt_branch(patt, value, env, false)
}

fn match_patt_branch<'src>(
    patt: &Spanned<Patt<'src>>,
    value: &ValueRef<'src>,
    env: &Env<'src>,
    constructor_checked: bool,
) -> Option<Result<Bindings<'src>, Diagnostic>> {
    let literal_constructor =
        |name, applied: &Struct<'src>| match definition_id(name, env, patt.span) {
            Ok(id) if id == Some(applied.ctor) => Some(Ok(())),
            Ok(_) => None,
            Err(error) => Some(Err(error)),
        };

    match (&patt.value, value.as_ref()) {
        (Patt::Wildcard, _) => Some(Ok(vec![])),
        (Patt::TemplateTag(tag), Value::Template(_)) => {
            let matched = resolve_tag(tag, env, patt.span)
                .transpose()?
                .and_then(|tag| same_template_tag(&tag, value));
            match matched {
                Ok(true) => Some(Ok(vec![])),
                Ok(false) => None,
                Err(err) => Some(Err(err)),
            }
        }
        (Patt::Members(target, members), v) => {
            match (target, v) {
                (_, Value::Definition(Definition::Module(_))) => {}
                (MemberTarget::Any, Value::Definition(_)) => {}
                (MemberTarget::Any, Value::Struct(s)) if builtin::tuple::contents(s).is_none() => {}
                (MemberTarget::Any, Value::Prim(_)) => {}
                _ => return None,
            }
            match_members(Some(members), v, env, patt.span)
        }
        (Patt::ModName(path), v @ Value::Definition(Definition::Module(_))) => {
            match resolve_path(path, env, patt.span).transpose()? {
                Ok(expected) => same_module(&expected, v).then(|| Ok(vec![])),
                Err(err) => Some(Err(err)),
            }
        }
        (Patt::FnName(path), v) => {
            let constructor = resolve_path(path, env, patt.span).transpose()?;
            Some(match constructor {
                Ok(ctor) if same_constructor(&ctor, v) => Ok(vec![]),
                Ok(_) => return None,
                Err(err) => Err(err),
            })
        }
        (Patt::FnSignature(query, None), Value::Template(value)) => {
            let fields = align_fields(&query.value, value.template.params.len())?;
            let scope = value.definition_scope();
            for (q, _) in fields {
                match match_signature(&q.value, &Patt::Wildcard, env, &scope, q.span) {
                    Ok(true) => (),
                    Ok(false) => return None,
                    Err(err) => return Some(Err(err)),
                }
            }
            Some(Ok(vec![]))
        }
        (Patt::FnSignature(query, members), Value::Definition(Definition::Function(closure))) => {
            match match_closure_signature(&query.value, closure, env) {
                Ok(true) => match_members(members.as_ref(), value, env, patt.span),
                Ok(false) => None,
                Err(err) => Some(Err(err)),
            }
        }
        (Patt::Lit(p), v) if p == v => Some(Ok(vec![])),
        (Patt::Str(text), Value::Struct(applied)) => {
            if let Err(error) = literal_constructor(builtin::str::literal::CTOR, applied)? {
                return Some(Err(error));
            }
            (builtin::str::contents(applied) == Some(text.as_str())).then(|| Ok(vec![]))
        }
        (Patt::Var(binder), _) => {
            Some(validated_binding(*binder, value.clone(), patt.span).map(|binding| vec![binding]))
        }
        (Patt::Or(alternatives), _) => alternatives
            .iter()
            .find_map(|alternative| match_patt(alternative, value, env)),
        (Patt::Union(branches), _) => {
            let branches = match resolve_union(branches, |path, span| {
                require_union_constructor(path, span, env).map(Some)
            })
            .transpose()?
            {
                Ok(branches) => branches,
                Err(err) => return Some(Err(err)),
            };

            let (ctor, _) = instance_parts(value)?;
            let (_, branch) = branches.into_iter().find(|(id, _)| *id == ctor)?;
            match_patt_branch(branch, value, env, true)
        }
        (Patt::Alias(AliasPatt { binder, patt }), _) => {
            let matched = match_patt_branch(patt, value, env, constructor_checked)?;
            Some(
                validated_binding(binder.value, value.clone(), binder.span).and_then(|alias| {
                    let mut bindings = vec![alias];
                    bindings.extend(matched?);
                    Ok(bindings)
                }),
            )
        }
        (Patt::Tuple(patterns), Value::Struct(applied)) => {
            if let Err(error) = literal_constructor(builtin::tuple::literal::CTOR, applied)? {
                return Some(Err(error));
            }
            match_fields(patterns, builtin::tuple::contents(applied)?, |v| v, env)
        }
        (Patt::Tuple(patterns), Value::Prim(Prim::Unit)) => match_fields(patterns, &[], |v| v, env),
        (Patt::Array(patterns), Value::Struct(applied)) => {
            if let Err(error) = literal_constructor(builtin::array::literal::CTOR, applied)? {
                return Some(Err(error));
            }

            let elements = builtin::array::contents(applied)?;
            let fields = align_sequence(patterns, elements.len())?;

            collect_field_bindings(fields, |(patt, pos)| match pos {
                FieldPosition::Element(i) => match_patt(patt, &elements[i], env),
                FieldPosition::Rest(range) => {
                    let Patt::Alias(alias) = &patt.value else {
                        unreachable!("only named rest patterns are emitted");
                    };
                    let rest = ValueRef::new(builtin::array::with_slice(applied, elements, range));
                    Some(
                        validated_binding(alias.binder.value, rest, alias.binder.span)
                            .map(|binding| vec![binding]),
                    )
                }
            })
        }
        (Patt::Struct(patt), _) => {
            let callee = if !constructor_checked && let Some(path) = &patt.path {
                match resolve_path(path, env, patt.args.span) {
                    Ok(value) => Some(value?),
                    Err(err) => return Some(Err(err)),
                }
            } else {
                None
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
                if patt.path.is_none()
                    && let Value::Struct(s) = value.as_ref()
                    && builtin::tuple::contents(s).is_some()
                {
                    return None;
                }
                let (ctor, args) = instance_parts(value)?;

                if let Some(callee) = callee
                    && constructor_id(&callee) != Some(ctor)
                {
                    return None;
                }

                match_fields(&patt.args.value, args, |arg| &arg.value, env)?
            };

            let members = match_members(patt.members.as_ref(), value, env, patt.args.span)?;

            Some(args.and_then(|mut args| {
                args.extend(members?);
                Ok(args)
            }))
        }
        _ => None,
    }
}

pub fn require_match<'src>(
    patt: &Spanned<Patt<'src>>,
    value: &ValueRef<'src>,
    env: &Env<'src>,
) -> Result<Bindings<'src>, Diagnostic> {
    match_patt(patt, value, env).ok_or_else(|| {
        Diagnostic::new(
            patt.span,
            format!("Pattern {} did not match value {value}", patt.value),
        )
    })?
}
