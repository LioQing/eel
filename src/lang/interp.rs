use std::{cell::RefCell, rc::Rc};

use super::{builtin, declare::*, diagnostic::Diagnostic};

mod methods;
mod pattern_matching;
mod template_comparison;

use self::pattern_matching::{match_patt, require_match};

fn insert_recursive_bindings<'src>(env: &mut Env<'src>, group: &Rc<RecursionGroup<'src>>) {
    for &name in group.modules.keys() {
        let module = ModuleRef::Recursive(Rc::clone(group), name);
        env.insert_mut(
            name,
            ValueRef::new(Value::Definition(Definition::Module(module))),
        );
    }
    for (closure_index, closure_def) in group.closures.iter().enumerate() {
        if let Some(name) = closure_def.rec_name {
            let closure = Value::Definition(Definition::Function(Closure {
                name: Some(name),
                group: Rc::clone(group),
                closure_index,
            }));
            env.insert_mut(name, ValueRef::new(closure));
        }
    }
    for template_def in &group.templates {
        let template = Value::Template(TemplateValue {
            template: Rc::clone(&template_def.template),
            scope: TemplateScope::Recursive(Rc::clone(group)),
        });
        env.insert_mut(template_def.name, ValueRef::new(template));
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

async fn apply_closure<'src, T, F>(
    closure: &Closure<'src>,
    args: impl ExactSizeIterator<Item = T>,
    mut evaluate: impl FnMut(T) -> F,
    call_span: Span,
    callee_span: Span,
) -> Result<Value<'src>, Diagnostic>
where
    F: Future<Output = Result<(ValueRef<'src>, Option<Span>), Diagnostic>>,
{
    let name = closure.name;
    let ClosureDef {
        id,
        params,
        code,
        self_name,
        ..
    } = closure.definition();

    if params.len() != args.len() {
        return Err(id.with_constructor_definition(Diagnostic::new(
            call_span,
            format!(
                "Expected {} arguments for function {}, but got {}",
                params.len(),
                name.map(|n| format!("`{n}`"))
                    .unwrap_or_else(|| "<anonymous>".to_string()),
                args.len(),
            ),
        )));
    }

    let body = match code {
        ClosureCode::Body(body) => builtin::with_span(Rc::clone(body), callee_span),
        ClosureCode::Constant(value) => {
            debug_assert!(params.is_empty());
            return Ok(value.as_ref().clone());
        }
    };

    let mut applied_env = closure.group.outer_env.clone();
    insert_recursive_bindings(&mut applied_env, &closure.group);

    let mut param_names = Vec::new();
    let mut values = Vec::with_capacity(args.len());
    for (patt, arg) in params.iter().zip(args) {
        // Evaluate in the caller's scope, then match with earlier parameters in scope.
        let (value, span) = evaluate(arg).await?;
        let bindings = require_match(patt, &value, &applied_env).map_err(|error| match span {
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

        values.push(StructArg { name, value });
    }

    Ok(Value::Struct(Struct {
        methods: closure.definition().methods.clone(),
        self_alias: self_name.map(|name| Rc::new(SelfAlias::new(name))),
        ctor: *id,
        name,
        body,
        args: values.into(),
        applied_env,
        initial_fields: param_names.into(),
    }))
}

impl<'src> Struct<'src> {
    /// Check the same outer declarations as initialize_fields without running initializers.
    pub fn declares_field(&self, field: &str) -> bool {
        if self.initial_fields.contains(&field) {
            return true;
        }
        let mut expr = &self.body.value;
        loop {
            expr = match expr {
                Expr::Let(Let { patt, body, .. }) => {
                    let mut found = false;
                    patt.value.visit_binders(&mut |b| found |= b.name == field);
                    if found {
                        return true;
                    }
                    &body.value
                }
                Expr::LetRec(LetRec { bindings, body }) => {
                    if bindings.iter().any(|b| b.binder.value.name == field) {
                        return true;
                    }
                    &body.value
                }
                _ => return false,
            };
        }
    }

    fn diagnostic_name(&self) -> String {
        match self.name {
            Some(name) => format!("Struct `{name}`"),
            None => "Struct".to_owned(),
        }
    }

    fn active_fields(&self) -> Option<Rc<RefCell<FieldScope<'src>>>> {
        self.self_alias
            .as_deref()
            .and_then(SelfAlias::active_fields)
    }

    // Add the instance only to the evaluation scope, never to its own stored environment.
    fn body_env(&self) -> Env<'src> {
        // TODO: This could extend or become part of a future field visibility modifier feature.
        let mut env = self.applied_env.clone();
        if let Some(alias) = &self.self_alias {
            env.insert_mut(alias.name, ValueRef::new(Value::Struct(self.clone())));
        }
        env
    }
}

impl DefinitionId<'_> {
    fn with_constructor_definition(self, error: Diagnostic) -> Diagnostic {
        match self {
            Self::Source(span) if span.start < span.end => {
                error.with_related(span, "Constructor defined here")
            }
            _ => error,
        }
    }
}

pub fn lookup_member<'src>(
    value: &Value<'src>,
    field: &str,
    env: &Env<'src>,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    EvalStack::new()
        .enter(|_| lookup_member_frame(value, field, env, span))
        .finish()
}

/// Returns the active field scope or evaluates the outer declarations to obtain it.
fn field_scope<'src>(applied: &Struct<'src>) -> Result<FieldScope<'src>, Diagnostic> {
    EvalStack::new()
        .enter(|_| field_scope_frame(applied))
        .finish()
}

fn public_field<'a, 'src>(
    (env, names): &'a FieldScope<'src>,
    field: &str,
) -> Option<&'a ValueRef<'src>> {
    env.get(field).filter(|_| names.contains(field))
}

pub fn module_bindings<'a, 'src>(
    module: &'a ModuleDef<'src>,
    span: Span,
) -> Result<&'a Env<'src>, Diagnostic> {
    EvalStack::new()
        .enter(|_| module_bindings_frame(module, span))
        .finish()
}

async fn module_bindings_frame<'a, 'src>(
    module: &'a ModuleDef<'src>,
    span: Span,
) -> Result<&'a Env<'src>, Diagnostic> {
    if let Some(env) = module.bindings.get() {
        return Ok(env);
    }
    if module.initializing.replace(true) {
        return Err(module.diagnostic(
            span,
            format!("Circular module initialization of `{}`", module.path),
        ));
    }

    let mut structure = module.structure().clone();
    if let Some(group) = module.group.upgrade() {
        insert_recursive_bindings(&mut structure.applied_env, &group);
    }

    let result = EvalFrame::enter_run(|_| field_scope_frame(&structure)).await;
    module.initializing.set(false);
    let (mut env, _) = result?;

    if module.group.strong_count() > 0 {
        // Only the exported bindings belong in the recursive module cache.
        env = module
            .exports
            .keys()
            .map(|&name| (name, env[name].clone()))
            .collect();
    }

    Ok(module.bindings.get_or_init(|| env))
}

async fn module_field<'src>(
    module: &ModuleRef<'src>,
    field: &str,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    let module = module.definition();
    if module.exports.contains_key(field) {
        let env = module_bindings_frame(&module, span).await?;
        Ok(Some(env[field].clone()))
    } else {
        let structure = module.structure();
        Ok(structure
            .applied_env
            .get(field)
            .filter(|_| structure.initial_fields.contains(&field))
            .cloned())
    }
}

async fn import_frame<'src>(
    import: &ImportedSymbol<'src>,
    span: Span,
) -> Result<ValueRef<'src>, Diagnostic> {
    let module = import.module.definition();
    let env = module_bindings_frame(&module, span)
        .await
        .map_err(|error| error.with_related(import.name.span, "Imported here"))?;
    Ok(env[import.name.value].clone())
}

pub fn lookup_binding<'src>(
    env: &Env<'src>,
    name: &str,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    match env.get(name).map(ValueRef::as_ref) {
        Some(Value::Import(import)) => EvalStack::new()
            .enter(|_| import_frame(import, span))
            .finish()
            .map(Some),
        _ => Ok(env.get(name).cloned()),
    }
}

async fn field_scope_frame<'src>(applied: &Struct<'src>) -> Result<FieldScope<'src>, Diagnostic> {
    if let Some(scope) = applied.active_fields() {
        return Ok(scope.borrow().clone());
    }
    let (scope, _) = initialize_fields(applied, &applied.body).await?;
    Ok(scope)
}

// Field lookup stops at the end of the outer declarations. Forcing continues
// with the remaining expression and the same environment.
async fn initialize_fields<'a, 'src>(
    applied: &Struct<'src>,
    mut expr: &'a Spanned<Expr<'src>>,
) -> Result<(FieldScope<'src>, &'a Spanned<Expr<'src>>), Diagnostic> {
    let mut env = applied.body_env();
    let initial = (
        env.clone(),
        applied.initial_fields.iter().copied().collect(),
    );

    let shared;
    let local;
    let fields = if let Some(alias) = &applied.self_alias {
        shared = alias.begin_fields(initial);
        shared.as_ref()
    } else {
        local = RefCell::new(initial);
        &local
    };

    loop {
        expr = match &expr.value {
            Expr::Let(Let { patt, init, body }) => {
                bind_frame(patt, init, &mut env).await?;
                let (scope, names) = &mut *fields.borrow_mut();
                *scope = env.clone();
                patt.value.visit_binders(&mut |binder| {
                    names.insert(binder.name);
                });
                body
            }
            Expr::LetRec(LetRec { bindings, body }) => {
                bind_rec_group(bindings, &mut env)?;
                let (scope, names) = &mut *fields.borrow_mut();
                *scope = env.clone();
                names.extend(bindings.iter().map(|binding| binding.binder.value.name));
                body
            }
            _ => break,
        };
    }

    Ok((fields.take(), expr))
}

fn definition_id<'src>(
    name: &str,
    env: &Env<'src>,
    span: Span,
) -> Result<Option<DefinitionId<'src>>, Diagnostic> {
    Ok(lookup_binding(env, name, span)?
        .as_deref()
        .and_then(constructor_id))
}

fn constructor_id<'src>(value: &Value<'src>) -> Option<DefinitionId<'src>> {
    match value {
        Value::Definition(Definition::Function(closure)) => Some(closure.definition().id),
        _ => None,
    }
}

fn instance_parts<'a, 'src>(
    value: &'a Value<'src>,
) -> Option<(DefinitionId<'src>, &'a [StructArg<'src>])> {
    match value {
        Value::Struct(s) => Some((s.ctor, &s.args)),
        Value::Prim(p) => Some((p.prim_type().constructor_id(), &[])),
        _ => None,
    }
}

fn resolve_path<'src>(
    path: &PattPath<'src>,
    env: &Env<'src>,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    let Some(mut value) = lookup_binding(env, path.root, span)? else {
        return Ok(None);
    };

    for field in &path.fields {
        let Some(member) = lookup_member(&value, field, env, span)? else {
            return Ok(None);
        };
        value = member;
    }

    Ok(Some(value))
}

fn same_module<'src>(left: &Value<'src>, right: &Value<'src>) -> bool {
    matches!((left, right), (
        Value::Definition(Definition::Module(a)),
        Value::Definition(Definition::Module(b))
    ) if a == b)
}

fn same_constructor<'src>(left: &Value<'src>, right: &Value<'src>) -> bool {
    match (left, right) {
        (Value::Template(l), Value::Template(r)) => l.same_definition(r),
        _ => constructor_id(left).is_some_and(|id| Some(id) == constructor_id(right)),
    }
}

fn eval_guard<'src>(guard: &Spanned<Expr<'src>>, env: Env<'src>) -> Result<bool, Diagnostic> {
    EvalStack::new().enter(|_| guard_frame(guard, env)).finish()
}

async fn guard_frame<'src>(
    guard: &Spanned<Expr<'src>>,
    env: Env<'src>,
) -> Result<bool, Diagnostic> {
    match eval_child(guard, env).await? {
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

fn validated_binding<'src>(
    binder: Binder<'src>,
    value: ValueRef<'src>,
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

enum ForceTarget<'src> {
    Struct(Struct<'src>),
    Unit,
}

fn expected_struct(value: &Value<'_>, span: Span) -> Diagnostic {
    if let Value::Definition(Definition::Module(module)) = value {
        let module = module.definition();
        return module.diagnostic(
            span,
            format!("Expected a struct, but got module `{}`", module.path),
        );
    }

    let error = Diagnostic::new(span, format!("Expected a struct, but got {value}"));
    match value {
        Value::Struct(applied) => applied.ctor.with_constructor_definition(error),
        Value::Definition(Definition::Function(closure)) => {
            closure.definition().id.with_constructor_definition(error)
        }
        _ => error,
    }
}

fn force_target<'src>(value: Value<'src>, span: Span) -> Result<ForceTarget<'src>, Diagnostic> {
    match value {
        Value::Struct(s) if builtin::tuple::contents(&s).is_none() => Ok(ForceTarget::Struct(s)),
        Value::Prim(_) => Ok(ForceTarget::Unit),
        _ => Err(expected_struct(&value, span)),
    }
}

/// Construct the same tree that `match_patt` takes apart. Hole arguments
/// have already been evaluated in the caller's scope and checked exactly once.
async fn fill_template<'src>(
    part: &Spanned<Patt<'src>>,
    holes: &Env<'src>,
    env: &Env<'src>,
) -> Result<Value<'src>, Diagnostic> {
    Ok(match &part.value {
        Patt::Var(binder) => {
            let value = &holes[&binder.name];
            validated_binding(*binder, value.clone(), part.span)?;
            value.as_ref().clone()
        }
        Patt::Alias(alias) => {
            let value = &holes[&alias.binder.value.name];
            require_match(part, value, env)?;
            value.as_ref().clone()
        }
        Patt::Lit(v) => v.clone(),
        Patt::FnName(path) => {
            let constructor = resolve_path(path, env, part.span)?.ok_or_else(|| {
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
        Patt::Tuple(parts) | Patt::Array(parts) => {
            let mut values = Vec::with_capacity(parts.len());
            for p in parts {
                values.push(ValueRef::new(
                    EvalFrame::enter_run(|_| fill_template(p, holes, env)).await?,
                ));
            }

            if matches!(part.value, Patt::Tuple(_)) {
                builtin::tuple::literal::create(values.into(), env, part.span)?
            } else {
                builtin::array::literal::create(values.into_iter().collect(), env, part.span)?
            }
        }
        Patt::Struct(StructPatt {
            path: Some(path),
            args,
            ..
        }) => {
            let callee = resolve_path(path, env, part.span)?.ok_or_else(|| {
                Diagnostic::new(part.span, format!("Constructor `{path}` not found"))
            })?;

            EvalFrame::enter_run(|_| {
                apply_function(
                    &callee,
                    args.value.iter(),
                    |p| async move {
                        fill_template(p, holes, env)
                            .await
                            .map(|v| (ValueRef::new(v), Some(p.span)))
                    },
                    CallOrigin::Ordinary,
                    part.span,
                    part.span,
                )
            })
            .await?
        }
        _ => unreachable!("non-constructible template"),
    })
}

async fn apply_function<'src, T, F>(
    callee: &Value<'src>,
    args: impl ExactSizeIterator<Item = T>,
    mut evaluate: impl FnMut(T) -> F,
    origin: CallOrigin,
    call_span: Span,
    callee_span: Span,
) -> Result<Value<'src>, Diagnostic>
where
    F: Future<Output = Result<(ValueRef<'src>, Option<Span>), Diagnostic>>,
{
    if origin == CallOrigin::Infix {
        let arity = callee.arity().ok_or_else(|| {
            Diagnostic::new(
                callee_span,
                format!("Expected an operator, but got {callee}"),
            )
        })?;

        let name = match callee {
            Value::Definition(Definition::Function(c)) => c.name,
            _ => None,
        };

        validate_operator_arity(name, arity, callee_span)?;
    }

    match callee {
        Value::Definition(Definition::Function(closure)) => {
            apply_closure(closure, args, evaluate, call_span, callee_span).await
        }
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
                holes.insert_mut(*name, evaluate(arg).await?.0);
            }

            let value =
                EvalFrame::enter_run(|_| fill_template(&template.pattern, &holes, &scope)).await?;

            if let Some(guard) = &template.guard
                && !guard_frame(guard, holes).await?
            {
                return Err(Diagnostic::new(guard.span, "Template guard was false")
                    .with_related(call_span, "Construction attempted here"));
            }

            Ok(value)
        }
        Value::Definition(Definition::Module(module)) => {
            let module = module.definition();
            Err(module.diagnostic(
                call_span,
                format!("Expected a function, but got module `{}`", module.path),
            ))
        }
        Value::Struct(applied) => {
            let hint = if builtin::tuple::contents(applied).is_none() {
                ". Use `.` to evaluate it"
            } else {
                ""
            };
            Err(applied.ctor.with_constructor_definition(Diagnostic::new(
                call_span,
                format!("Expected a function, but got {callee}{hint}"),
            )))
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
    EvalStack::new()
        .enter(|_| bind_frame(patt, expr, env))
        .finish()
}

async fn bind_frame<'src>(
    patt: &Spanned<Patt<'src>>,
    expr: &Spanned<Expr<'src>>,
    env: &mut Env<'src>,
) -> Result<(), Diagnostic> {
    let Patt::Var(binder) = patt.value else {
        let value = ValueRef::new(eval_child(expr, env.clone()).await?);
        let bindings = require_match(patt, &value, env)
            .map_err(|error| error.with_related(expr.span, "Initializer supplied here"))?;

        insert_bindings(env, bindings);
        return Ok(());
    };

    // A simple name can introduce a recursive function definition or a named alias.
    let v = match &expr.value {
        Expr::Fn(f) => named_function(
            binder.name,
            f,
            env.clone(),
            methods::table(&f.body.value, false),
        ),
        Expr::Mod(body) => Value::Definition(Definition::Module(inline_module(
            binder.name,
            patt.span,
            body,
            env.clone(),
            Default::default(),
        ))),
        _ => {
            let mut v = eval_child(expr, env.clone()).await?;
            // An alias changes the display and struct name, not the scope.
            if let Value::Definition(Definition::Function(closure)) = &mut v {
                closure.name = Some(binder.name);
            }
            v
        }
    };

    let binding = validated_binding(binder, ValueRef::new(v), patt.span)
        .map_err(|error| error.with_related(expr.span, "Initializer supplied here"))?;

    env.insert_mut(binding.name, binding.value);
    Ok(())
}

fn named_function<'src>(
    name: &'src str,
    f: &FnExpr<'src, Rc<Spanned<Expr<'src>>>>,
    env: Env<'src>,
    methods: Option<Rc<MethodTable<'src>>>,
) -> Value<'src> {
    Value::Definition(Definition::Function(Closure {
        name: Some(name),
        group: Rc::new(RecursionGroup {
            modules: Default::default(),
            outer_env: env,
            templates: Box::default(),
            closures: Box::new([ClosureDef {
                methods,
                self_name: f.self_name,
                rec_name: Some(name),
                id: DefinitionId::Source(f.params.span),
                params: f.params.value.clone(),
                code: ClosureCode::Body(Rc::clone(&f.body)),
            }]),
        }),
        closure_index: 0,
    }))
}

fn inline_module<'src>(
    name: &str,
    definition_span: Span,
    body: &Rc<Spanned<Expr<'src>>>,
    env: Env<'src>,
    group: std::rc::Weak<RecursionGroup<'src>>,
) -> ModuleRef<'src> {
    let mut exports = std::collections::HashMap::new();
    let mut tail = body.as_ref();
    loop {
        tail = match &tail.value {
            Expr::Let(binding) => {
                binding.patt.value.visit_binders(&mut |b| {
                    exports.insert(b.name, b.fixity);
                });
                &binding.body
            }
            Expr::LetRec(group) => {
                for binding in &group.bindings {
                    let b = binding.binder.value;
                    exports.insert(b.name, b.fixity);
                }
                &group.body
            }
            _ => break,
        }
    }
    ModuleRef::Inline(Rc::new(ModuleDef {
        group,
        path: name.to_owned(),
        definition_span,
        exports,
        initializing: Default::default(),
        bindings: Default::default(),
        structure: Struct {
            methods: None,
            self_alias: None,
            ctor: DefinitionId::Module(body.span),
            name: None,
            body: Rc::clone(body),
            args: Rc::default(),
            applied_env: env,
            initial_fields: Default::default(),
        }
        .into(),
    }))
}

/// Validates all definitions before installing any recursive bindings.
pub fn bind_rec_group<'src>(
    bindings: &[RecBinding<'src, Expr<'src>>],
    env: &mut Env<'src>,
) -> Result<(), Diagnostic> {
    let mut closures = Vec::new();
    let mut templates = Vec::new();
    let mut modules = Vec::new();
    for binding in bindings {
        let Binder { name, fixity } = binding.binder.value;
        match &binding.init.value {
            Expr::Mod(body) => modules.push((name, binding.binder.span, body)),
            Expr::Fn(FnExpr {
                params,
                body,
                self_name,
            }) => {
                if fixity.is_some() {
                    validate_operator_arity(Some(name), params.value.len(), params.span)?;
                }
                closures.push(ClosureDef {
                    methods: methods::table(&body.value, env.contains_key("bundled methods")),
                    self_name: *self_name,
                    rec_name: Some(name),
                    id: DefinitionId::Source(params.span),
                    params: params.value.clone(),
                    code: ClosureCode::Body(Rc::clone(body)),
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
            _ => unreachable!("invalid recursive initializer"),
        }
    }

    let group = Rc::new_cyclic(|group| RecursionGroup {
        modules: modules
            .into_iter()
            .map(|(name, span, body)| {
                (
                    name,
                    inline_module(name, span, body, env.clone(), group.clone()),
                )
            })
            .collect(),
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
    let applied = EvalStack::new()
        .enter(|_| apply_closure(closure, std::iter::empty(), std::future::ready, span, span))
        .finish()?;
    let Value::Struct(applied) = applied else {
        return Err(expected_struct(&applied, span));
    };
    Ok(applied)
}

/// The equivalent of `f(arg).` for a native caller with an evaluated argument.
pub fn eval_unary_function<'src>(
    function: &Value<'src>,
    arg: ValueRef<'src>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    EvalStack::new()
        .enter(|_| callback(function, [arg], span))
        .finish()
}

/// Keep nested iterator callbacks on the evaluator stack, including callbacks
/// that themselves run another fold.
pub(super) async fn callback<'src, const N: usize>(
    function: &Value<'src>,
    args: [ValueRef<'src>; N],
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    let applied = apply_function(
        function,
        args.into_iter(),
        |arg| std::future::ready(Ok((arg, None))),
        CallOrigin::Ordinary,
        span,
        span,
    )
    .await?;
    match force_target(applied, span)? {
        ForceTarget::Struct(applied) => {
            let (env, body) = struct_body_frame(&applied, &applied.body, span).await?;
            eval_child(body, env).await
        }
        ForceTarget::Unit => Ok(Value::Prim(Prim::Unit)),
    }
}

pub fn eval_struct<'src>(applied: &Struct<'src>, span: Span) -> Result<Value<'src>, Diagnostic> {
    EvalStack::new()
        .enter(|_| async {
            let (env, body) = struct_body_frame(applied, &applied.body, span).await?;
            eval_frame(body, env).await
        })
        .finish()
}

async fn struct_body_frame<'a, 'src>(
    applied: &Struct<'src>,
    body: &'a Spanned<Expr<'src>>,
    span: Span,
) -> Result<(Env<'src>, &'a Spanned<Expr<'src>>), Diagnostic> {
    if applied.self_alias.is_none() {
        return Ok((applied.body_env(), body));
    }

    if applied.active_fields().is_some() {
        return Err(applied.ctor.with_constructor_definition(Diagnostic::new(
            span,
            format!(
                "{} cannot be forced during initialization",
                applied.diagnostic_name()
            ),
        )));
    }

    let ((env, _), body) = initialize_fields(applied, body).await?;
    Ok((env, body))
}

async fn lookup_field_frame<'src>(
    applied: &Struct<'src>,
    field: &str,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    if let Some(scope) = applied.active_fields() {
        return public_field(&scope.borrow(), field)
            .cloned()
            .map(Some)
            .ok_or_else(|| {
                applied.ctor.with_constructor_definition(Diagnostic::new(
                    span,
                    format!(
                        "{} cannot provide field `{field}` during initialization",
                        applied.diagnostic_name()
                    ),
                ))
            });
    }
    if let Some(plan) = applied.methods.as_ref().and_then(|t| t.get(field)) {
        let mut env = applied.body_env();
        let ((name, method), dependencies) = plan.split_last().unwrap();
        for (n, f) in dependencies {
            let value = named_function(n, f, env.clone(), None);
            env.insert_mut(n, ValueRef::new(value));
        }
        return Ok(Some(ValueRef::new(named_function(name, method, env, None))));
    }
    let (scope, _) = initialize_fields(applied, &applied.body).await?;
    Ok(public_field(&scope, field).cloned())
}

async fn lookup_member_frame<'src>(
    value: &Value<'src>,
    field: &str,
    env: &Env<'src>,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    match value {
        Value::Struct(applied) => lookup_field_frame(applied, field, span).await,
        Value::Prim(receiver) => match primitive_wrapper(receiver, env, span).await? {
            Some(wrapped) => lookup_field_frame(&wrapped, field, span).await,
            None => Ok(None),
        },
        Value::Definition(def) if let Some(module) = def.members() => {
            module_field(module, field, span).await
        }
        _ => Ok(None),
    }
}

fn missing_member(value: &Value<'_>, field: Spanned<&str>, span: Span) -> Diagnostic {
    let name = field.value;
    match value {
        Value::Prim(p) => Diagnostic::new(
            field.span,
            format!("Primitive type `{}` has no field `{name}`", p.prim_type()),
        ),
        Value::Struct(applied) => applied.ctor.with_constructor_definition(Diagnostic::new(
            field.span,
            format!("{} has no field `{name}`", applied.diagnostic_name()),
        )),
        Value::Definition(def) if let Some(module) = def.members() => {
            let module = module.definition();
            module.diagnostic(
                field.span,
                format!("Module `{}` has no field `{name}`", module.path),
            )
        }
        _ => expected_struct(value, span),
    }
}

fn primitive_fields<'src>(
    receiver: &Prim,
    env: &Env<'src>,
    span: Span,
) -> Result<FieldScope<'src>, Diagnostic> {
    EvalStack::new()
        .enter(|_| async {
            match primitive_wrapper(receiver, env, span).await? {
                Some(wrapped) => field_scope_frame(&wrapped).await,
                None => Ok(FieldScope::default()),
            }
        })
        .finish()
}

async fn primitive_wrapper<'src>(
    receiver: &Prim,
    env: &Env<'src>,
    span: Span,
) -> Result<Option<Struct<'src>>, Diagnostic> {
    let ty = receiver.prim_type();
    let Some(factory) = env.get(builtin::prim::method_factory(ty)) else {
        return Ok(None);
    };

    let factory = match factory.as_ref() {
        Value::Import(import) => import_frame(import, span).await?,
        _ => factory.clone(),
    };
    let Value::Definition(Definition::Function(factory)) = factory.as_ref() else {
        unreachable!("primitive method factory must be a closure");
    };

    let Value::Struct(mut wrapped) = apply_closure(
        factory,
        std::iter::once(ValueRef::new(Value::Prim(receiver.clone()))),
        |value| std::future::ready(Ok((value, None))),
        span,
        span,
    )
    .await?
    else {
        unreachable!("primitive method factory must produce a struct");
    };

    // The receiver is in scope for the methods, but is not a public field.
    wrapped.initial_fields = Rc::default();
    Ok(Some(wrapped))
}

/// Evaluates the expression in the given environment and returns the resulting value.
pub fn eval<'src>(expr: &Spanned<Expr<'src>>, env: Env<'src>) -> Result<Value<'src>, Diagnostic> {
    EvalStack::new().enter(|_| eval_frame(expr, env)).finish()
}

// Suspend the caller on the evaluator stack until its child has a value.
async fn eval_child<'src>(
    expr: &Spanned<Expr<'src>>,
    env: Env<'src>,
) -> Result<Value<'src>, Diagnostic> {
    EvalFrame::enter_run(|_| eval_frame(expr, env)).await
}

async fn apply_call<'src>(
    function: &Value<'src>,
    call: &Call<Expr<'src>>,
    span: Span,
    env: &Env<'src>,
) -> Result<Value<'src>, Diagnostic> {
    apply_function(
        function,
        call.args.value.iter(),
        |arg| async move {
            let value = eval_child(arg, env.clone()).await?;
            Ok((ValueRef::new(value), Some(arg.span)))
        },
        call.origin,
        span,
        call.callee.span,
    )
    .await
}

async fn eval_frame<'src>(
    expr: &Spanned<Expr<'src>>,
    mut env: Env<'src>,
) -> Result<Value<'src>, Diagnostic> {
    // Tail positions borrow subexpressions. A force switches to a new body,
    // so retain its Rc while walking that body's subexpressions.
    let mut forced_body;
    let mut expr = expr;
    'tail: loop {
        return Ok(match &expr.value {
            Expr::Err => unreachable!(), // Valid AST does not contain Expr::Err
            Expr::Lit(v) => v.clone(),
            Expr::Template(template) => Value::Template(TemplateValue {
                template: Rc::clone(template),
                scope: TemplateScope::Captured(env),
            }),
            Expr::Str(text) => builtin::str::literal::create(Rc::clone(text), &env, expr.span)?,
            Expr::Var(x) => match env.get(*x).map(ValueRef::as_ref) {
                Some(Value::Import(import)) => {
                    import_frame(import, expr.span).await?.as_ref().clone()
                }
                Some(value) => value.clone(),
                None => {
                    return Err(Diagnostic::new(
                        expr.span,
                        format!("Variable `{x}` not found"),
                    ));
                }
            },
            Expr::Tuple(elements) | Expr::Array(elements) => {
                let mut values = Vec::with_capacity(elements.len());
                for element in elements {
                    values.push(ValueRef::new(eval_child(element, env.clone()).await?));
                }
                if matches!(expr.value, Expr::Tuple(_)) {
                    builtin::tuple::literal::create(values.into(), &env, expr.span)?
                } else {
                    builtin::array::literal::create(values.into_iter().collect(), &env, expr.span)?
                }
            }
            Expr::Call(call) => {
                let function = eval_child(&call.callee, env.clone()).await?;
                apply_call(&function, call, expr.span, &env).await?
            }
            Expr::Eval(Eval { operand, field }) => {
                let value = if field.is_none()
                    && let Expr::Call(call) = &operand.value
                    && call.origin == CallOrigin::Infix
                    && let [left, right] = call.args.value.as_slice()
                {
                    let function = eval_child(&call.callee, env.clone()).await?;
                    // Only bundled forwarding bodies have an internal span.
                    // Use the definition's original name, never its local alias.
                    if let Value::Definition(Definition::Function(f)) = &function
                        && let ClosureCode::Body(body) = &f.definition().code
                        && body.span.end == 0
                        && let Some(op) = f.definition().rec_name
                        && matches!(f.definition().params.as_slice(), [a, b]
                            if matches!(a.value, Patt::Var(_)) && matches!(b.value, Patt::Var(_)))
                    {
                        let a = eval_child(left, env.clone()).await?;
                        let b = eval_child(right, env.clone()).await?;
                        if let (Value::Prim(x), Value::Prim(y)) = (&a, &b)
                            && let Some(result) = builtin::prim::binary(op, x, y)
                        {
                            return Ok(Value::Prim(result));
                        }
                        apply_closure(
                            f,
                            [(a, left.span), (b, right.span)].into_iter(),
                            |(v, span)| std::future::ready(Ok((ValueRef::new(v), Some(span)))),
                            operand.span,
                            call.callee.span,
                        )
                        .await?
                    } else {
                        apply_call(&function, call, operand.span, &env).await?
                    }
                } else {
                    eval_child(operand, env.clone()).await?
                };
                if let Some(field) = field {
                    lookup_member_frame(&value, field.value, &env, field.span)
                        .await?
                        .ok_or_else(|| missing_member(&value, *field, expr.span))?
                        .as_ref()
                        .clone()
                } else {
                    let span = expr.span;
                    match force_target(value, span)? {
                        ForceTarget::Struct(applied) => {
                            forced_body = Rc::clone(&applied.body);
                            (env, expr) = struct_body_frame(&applied, &forced_body, span).await?;
                            continue;
                        }
                        ForceTarget::Unit => Value::Prim(Prim::Unit),
                    }
                }
            }
            Expr::Mod(body) => Value::Definition(Definition::Module(inline_module(
                "<anonymous>",
                expr.span,
                body,
                env,
                Default::default(),
            ))),
            Expr::Fn(FnExpr {
                params,
                body,
                self_name,
            }) => Value::Definition(Definition::Function(Closure {
                name: None,
                group: Rc::new(RecursionGroup {
                    modules: Default::default(),
                    outer_env: env,
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        methods: None,
                        self_name: *self_name,
                        rec_name: None,
                        id: DefinitionId::Source(params.span),
                        params: params.value.clone(),
                        code: ClosureCode::Body(Rc::clone(body)),
                    }]),
                }),
                closure_index: 0,
            })),
            Expr::If(If {
                condition,
                then_branch,
                else_branch,
            }) => {
                let v = eval_child(condition, env.clone()).await?;
                let Value::Prim(Prim::Bool(b)) = v else {
                    return Err(Diagnostic::new(
                        condition.span,
                        format!("Expected a boolean condition, but got {v}"),
                    ));
                };

                expr = if b { then_branch } else { else_branch };
                continue;
            }
            Expr::Case(Case { scrutinee, arms }) => {
                let v = ValueRef::new(eval_child(scrutinee, env.clone()).await?);

                for CaseArm { patt, guard, body } in &arms.value {
                    let Some(bindings) = match_patt(patt, &v, &env) else {
                        continue;
                    };

                    let bindings = bindings.map_err(|error| {
                        error.with_related(scrutinee.span, "Value matched here")
                    })?;

                    let mut arm_env = env.clone();
                    insert_bindings(&mut arm_env, bindings);
                    if let Some(guard) = guard
                        && !guard_frame(guard, arm_env.clone()).await?
                    {
                        continue;
                    }
                    expr = body;
                    env = arm_env;
                    continue 'tail;
                }

                return Err(Diagnostic::new(
                    expr.span,
                    format!("No pattern matched for value {v}"),
                ));
            }
            Expr::Let(Let { patt, init, body }) => {
                bind_frame(patt, init, &mut env).await?;
                expr = body;
                continue;
            }
            Expr::LetRec(LetRec { bindings, body }) => {
                bind_rec_group(bindings, &mut env)?;
                expr = body;
                continue;
            }
            Expr::Scope(body) => {
                expr = body;
                continue;
            }
            Expr::Iter(op) => EvalFrame::enter_run(|_| op.run(&env, expr.span)).await?,
            Expr::Builtin(f) => f(expr, &env)?,
        });
    }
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
                value: ValueRef::new(value),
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
            self_name: None,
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
                Value::Definition(Definition::Function(Closure {
                    name: Some("id"),
                    group: Rc::new(RecursionGroup {
                        modules: Default::default(),
                        outer_env: Default::default(),
                        templates: Box::default(),
                        closures: Box::new([ClosureDef {
                            methods: None,
                            self_name: None,
                            id: DefinitionId::Source((0..0).into()),
                            rec_name: None,
                            params: vec!["y".into()],
                            code: ClosureCode::Body(Rc::new(spanned(Expr::Var("y")))),
                        }]),
                    }),
                    closure_index: 0,
                })),
            ),
        ]);

        // id(x).
        let expr = evaluate(call(var("id"), vec![var("x")]));

        assert_eval(expr, env, Value::Prim(Prim::Int(42)));
    }

    #[test]
    fn test_call_closure() {
        let body = Rc::new(Spanned::new(Expr::Var("y"), 8..9));
        let id = Value::Definition(Definition::Function(Closure {
            name: Some("id"),
            group: Rc::new(RecursionGroup {
                modules: Default::default(),
                outer_env: Default::default(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    methods: None,
                    self_name: None,
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: Some("id"),
                    params: vec!["y".into()],
                    code: ClosureCode::Body(Rc::clone(&body)),
                }]),
            }),
            closure_index: 0,
        }));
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
                self_alias: None,
                ctor: DefinitionId::Source((0..0).into()),
                name: Some("id"),
                body: Rc::clone(&body),
                args: Rc::from([StructArg {
                    name: Some("y"),
                    value: ValueRef::new(Value::Prim(Prim::Int(42)))
                }]),
                applied_env: env_from([("id", id), ("y", Value::Prim(Prim::Int(42)))]),
                methods: None,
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
        assert!(ValueRef::ptr_eq(
            &args[0].value,
            applied_env.get("y").unwrap()
        ));
    }

    #[test]
    fn test_eval_struct() {
        let x_arg = ValueRef::new(Value::Prim(Prim::Int(43)));
        let applied_env =
            env_from([("y", Value::Prim(Prim::Float(3.14)))]).insert("x", x_arg.clone());
        let env = env_from([
            ("x", Value::Prim(Prim::Int(42))),
            ("y", Value::Prim(Prim::Float(3.14))),
            (
                "x_struct",
                Value::Struct(Struct {
                    self_alias: None,
                    ctor: DefinitionId::Source((0..0).into()),
                    name: Some("x_struct"),
                    body: Rc::new(var("x")),
                    args: Rc::from([StructArg {
                        name: Some("x"),
                        value: x_arg,
                    }]),
                    applied_env,
                    methods: None,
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
            Value::Definition(Definition::Function(Closure {
                name: None,
                group: Rc::new(RecursionGroup {
                    modules: Default::default(),
                    outer_env: env,
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        methods: None,
                        self_name: None,
                        id: DefinitionId::Source((0..0).into()),
                        rec_name: None,
                        params: vec!["y".into()],
                        code: ClosureCode::Body(Rc::new(spanned(Expr::Var("y")))),
                    }]),
                }),
                closure_index: 0,
            })),
        );
    }

    #[test]
    fn test_closures_share_snapshot_until_shadowing() {
        let env = env_from([
            ("x", Value::Prim(Prim::Int(1))),
            ("y", Value::Prim(Prim::Int(2))),
        ]);
        let function = function(vec![], var("x"));
        let Value::Definition(Definition::Function(first)) = eval(&function, env.clone()).unwrap()
        else {
            panic!("expected a closure");
        };
        let Value::Definition(Definition::Function(second)) = eval(&function, env.clone()).unwrap()
        else {
            panic!("expected a closure");
        };
        let (ClosureCode::Body(first_body), ClosureCode::Body(second_body)) =
            (&first.definition().code, &second.definition().code)
        else {
            panic!("expected deferred bodies");
        };
        assert!(Rc::ptr_eq(first_body, second_body));
        let first = &first.group.outer_env;
        assert!(first.ptr_eq(&env));
        assert!(second.group.outer_env.ptr_eq(first));

        let shadow = binding("x", int(42), function);
        let Value::Definition(Definition::Function(shadowed)) = eval(&shadow, env.clone()).unwrap()
        else {
            panic!("expected a closure");
        };
        let shadowed = &shadowed.group.outer_env;
        assert!(!shadowed.ptr_eq(first));
        assert_eq!(first.get("x").unwrap().as_ref(), &Value::Prim(Prim::Int(1)));
        assert_eq!(
            shadowed.get("x").unwrap().as_ref(),
            &Value::Prim(Prim::Int(42))
        );
        assert!(ValueRef::ptr_eq(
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
        assert!(ValueRef::ptr_eq(
            &args[0].value,
            applied_env.get("x").unwrap()
        ));

        let env = env_from([("value", value.clone())]);
        let force = evaluate(var("value"));
        for _ in 0..2 {
            let Value::Definition(Definition::Function(closure)) =
                eval(&force, env.clone()).unwrap()
            else {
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
                    value: ValueRef::new(Value::Prim(Prim::Int(42))),
                },
                Binding {
                    name: "y",
                    value: ValueRef::new(Value::Prim(Prim::Int(3))),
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
            Value::Definition(Definition::Function(Closure {
                name: Some("id"),
                group: Rc::new(RecursionGroup {
                    modules: Default::default(),
                    outer_env: env,
                    templates: Box::default(),
                    closures: Box::new([ClosureDef {
                        methods: None,
                        self_name: None,
                        id: DefinitionId::Source((0..0).into()),
                        rec_name: Some("id"),
                        params: vec!["y".into()],
                        code: ClosureCode::Body(Rc::new(spanned(Expr::Var("y")))),
                    }]),
                }),
                closure_index: 0,
            })),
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
                    value: ValueRef::new(Value::Prim(Prim::Int(42))),
                },
                Binding {
                    name: "y",
                    value: ValueRef::new(Value::Prim(Prim::Int(3))),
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
        let closure = Value::Definition(Definition::Function(Closure {
            name: Some("f"),
            group: Rc::new(RecursionGroup {
                modules: Default::default(),
                outer_env: env_from([("x", Value::Prim(Prim::Int(42)))]),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    methods: None,
                    self_name: None,
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec![],
                    code: ClosureCode::Body(Rc::new(var("x"))),
                }]),
            }),
            closure_index: 0,
        }));
        let expr = evaluate(call(var("f"), vec![]));
        assert_eval(
            expr,
            env_from([("f", closure), ("x", Value::Prim(Prim::Int(99)))]),
            Value::Prim(Prim::Int(42)),
        );
    }

    #[test]
    fn test_parameters_shadow_captured_bindings() {
        let closure = Value::Definition(Definition::Function(Closure {
            name: Some("make"),
            group: Rc::new(RecursionGroup {
                modules: Default::default(),
                outer_env: env_from([("x", Value::Prim(Prim::Int(99)))]),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    methods: None,
                    self_name: None,
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec!["x".into()],
                    code: ClosureCode::Body(Rc::new(function(vec![], var("x")))),
                }]),
            }),
            closure_index: 0,
        }));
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
                    self_name: None,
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
        let Value::Definition(Definition::Function(first)) = env.get("first").unwrap().as_ref()
        else {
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
        let ClosureCode::Body(first_body) = &first.definition().code else {
            panic!("expected a deferred body");
        };
        assert!(Rc::ptr_eq(first_body, &body));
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
        let closure = Value::Definition(Definition::Function(Closure {
            name: Some("f"),
            group: Rc::new(RecursionGroup {
                modules: Default::default(),
                outer_env: Default::default(),
                templates: Box::default(),
                closures: Box::new([ClosureDef {
                    methods: None,
                    self_name: None,
                    id: DefinitionId::Source((0..0).into()),
                    rec_name: None,
                    params: vec![],
                    code: ClosureCode::Body(Rc::new(Spanned::new(Expr::Var("x"), 12..13))),
                }]),
            }),
            closure_index: 0,
        }));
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
                    match_patt(&pattern, &ValueRef::new(value.clone()), &pattern_env())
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
            match_patt(&pattern, &ValueRef::new(value.clone()), &pattern_env())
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
        let bindings = match_patt(&pattern, &ValueRef::new(value.clone()), &pattern_env())
            .transpose()
            .unwrap()
            .unwrap();
        assert_eq!(
            bindings,
            vec![
                Binding {
                    name: "a",
                    value: ValueRef::new(Value::Prim(Prim::Int(42))),
                },
                Binding {
                    name: "b",
                    value: ValueRef::new(Value::Prim(Prim::Int(7))),
                },
            ]
        );
        let Value::Struct(pair) = &value else {
            panic!("expected a struct");
        };
        for (binding, arg) in bindings.iter().zip(pair.args.iter()) {
            assert!(ValueRef::ptr_eq(&binding.value, &arg.value));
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
            match_patt(&pattern, &ValueRef::new(value.clone()), &pattern_env())
                .transpose()
                .unwrap(),
            Some(vec![
                Binding {
                    name: "a",
                    value: ValueRef::new(Value::Prim(Prim::Int(7))),
                },
                Binding {
                    name: "b",
                    value: ValueRef::new(Value::Prim(Prim::Int(42))),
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
                match_patt(&pattern, &ValueRef::new(value.clone()), &pattern_env())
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
                pattern_env().insert("tag", ValueRef::new(Value::Prim(Prim::Int(99)))),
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
