use std::rc::Rc;

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic};

use super::{
    pattern_matching::{compare_unions, require_union_constructor},
    resolve_path, same_constructor, same_module,
};

pub fn resolve_tag<'src>(
    tag: &TemplateTag<'src>,
    env: &Env<'src>,
    span: Span,
) -> Result<Option<ValueRef<'src>>, Diagnostic> {
    match tag {
        TemplateTag::Named(path) => resolve_path(path, env, span),
        TemplateTag::Inline(template) => Ok(Some(ValueRef::new(Value::Template(TemplateValue {
            template: Rc::clone(template),
            scope: TemplateScope::Captured(env.clone()),
        })))),
    }
}

pub fn same_template_tag<'src>(
    left: &Value<'src>,
    right: &Value<'src>,
) -> Result<bool, Diagnostic> {
    compare_tags(left, right, None)
}

fn compare_tags<'src>(
    left: &Value<'src>,
    right: &Value<'src>,
    active: Option<&TemplatePair<'_, 'src>>,
) -> Result<bool, Diagnostic> {
    match (left, right) {
        (Value::Template(left), Value::Template(right)) => compare_templates(left, right, active),
        _ => Ok(false),
    }
}

struct TemplatePair<'a, 'src> {
    left: &'a TemplateValue<'src>,
    right: &'a TemplateValue<'src>,
    locals: &'a [LocalPair<'src>],
    parent: Option<&'a Self>,
}

type LocalPair<'src> = (Option<&'src str>, Option<&'src str>);

fn compare_templates<'src>(
    left: &TemplateValue<'src>,
    right: &TemplateValue<'src>,
    active: Option<&TemplatePair<'_, 'src>>,
) -> Result<bool, Diagnostic> {
    compare_templates_with_locals(left, right, active, &[])
}

fn compare_templates_with_locals<'src>(
    left: &TemplateValue<'src>,
    right: &TemplateValue<'src>,
    active: Option<&TemplatePair<'_, 'src>>,
    locals: &[LocalPair<'src>],
) -> Result<bool, Diagnostic> {
    // A recursive reference may bring us back to the same pair. Its enclosing
    // comparison still checks the rest of both definitions for differences.
    let mut ancestor = active;
    while let Some(pair) = ancestor {
        if left.same_definition(pair.left)
            && right.same_definition(pair.right)
            && locals == pair.locals
        {
            return Ok(true);
        }
        ancestor = pair.parent;
    }

    let pair = TemplatePair {
        left,
        right,
        locals,
        parent: active,
    };
    TemplateComparison {
        left: &left.definition_scope(),
        right: &right.definition_scope(),
        locals: locals.to_vec(),
        active: &pair,
    }
    .template(&left.template, &right.template)
}

fn compare_pairs<T>(
    left: &[T],
    right: &[T],
    compare: impl FnMut(&T, &T) -> Result<bool, Diagnostic>,
) -> Result<bool, Diagnostic> {
    compare_items(left.iter(), right.iter(), compare)
}

fn compare_items<T>(
    left: impl ExactSizeIterator<Item = T>,
    right: impl ExactSizeIterator<Item = T>,
    mut compare: impl FnMut(T, T) -> Result<bool, Diagnostic>,
) -> Result<bool, Diagnostic> {
    if left.len() != right.len() {
        return Ok(false);
    }

    for (left, right) in left.zip(right) {
        if !compare(left, right)? {
            return Ok(false);
        }
    }

    Ok(true)
}

fn compare_optional<T>(
    left: &Option<T>,
    right: &Option<T>,
    compare: impl FnOnce(&T, &T) -> Result<bool, Diagnostic>,
) -> Result<bool, Diagnostic> {
    match (left, right) {
        (Some(left), Some(right)) => compare(left, right),
        _ => Ok(left.is_none() && right.is_none()),
    }
}

fn compare_captured_values<'src>(
    left: &Value<'src>,
    right: &Value<'src>,
    active: Option<&TemplatePair<'_, 'src>>,
) -> Result<bool, Diagnostic> {
    Ok(match (left, right) {
        (Value::Template(a), Value::Template(b)) => compare_templates(a, b, active)?,
        (
            Value::Definition(Definition::Function(a)),
            Value::Definition(Definition::Function(b)),
        ) => {
            let a_def = a.definition();
            let b_def = b.definition();
            match (&a_def.code, &b_def.code) {
                (ClosureCode::Constant(_), ClosureCode::Constant(_)) => a_def.id == b_def.id,
                _ => Rc::ptr_eq(&a.group, &b.group) && a.closure_index == b.closure_index,
            }
        }
        (Value::Struct(a), Value::Struct(b))
            if a.ctor == b.ctor
                && let (Some(a), Some(b)) =
                    (builtin::array::contents(a), builtin::array::contents(b)) =>
        {
            compare_items(a.iter(), b.iter(), |a, b| {
                compare_captured_values(a, b, active)
            })?
        }
        (Value::Struct(a), Value::Struct(b)) if a.ctor == b.ctor => {
            match (builtin::str::contents(a), builtin::str::contents(b)) {
                (None, None) => match (builtin::tuple::contents(a), builtin::tuple::contents(b)) {
                    (Some(a), Some(b)) => {
                        compare_pairs(a, b, |a, b| compare_captured_values(a, b, active))?
                    }
                    (None, None) => compare_pairs(&a.args, &b.args, |a, b| {
                        compare_captured_values(&a.value, &b.value, active)
                    })?,
                    _ => false,
                },
                (a, b) => a == b,
            }
        }
        (Value::Definition(Definition::Module(a)), Value::Definition(Definition::Module(b))) => {
            a == b
        }
        (Value::Prim(a), Value::Prim(b)) => a == b,
        (Value::Native(NativeValue::Array(a)), Value::Native(NativeValue::Array(b))) => {
            compare_items(a.iter(), b.iter(), |a, b| {
                compare_captured_values(a, b, active)
            })?
        }
        (Value::Native(NativeValue::Collection(a)), Value::Native(NativeValue::Collection(b))) => {
            a == b
        }
        (Value::Native(NativeValue::FileHandle(a)), Value::Native(NativeValue::FileHandle(b))) => {
            a == b
        }
        (Value::Native(NativeValue::Str(a)), Value::Native(NativeValue::Str(b))) => a == b,
        (Value::Native(NativeValue::Tuple(a)), Value::Native(NativeValue::Tuple(b))) => {
            compare_pairs(a, b, |a, b| compare_captured_values(a, b, active))?
        }
        _ => false,
    })
}

#[derive(Clone)]
struct TemplateComparison<'a, 'src> {
    left: &'a Env<'src>,
    right: &'a Env<'src>,
    // Paired lexical bindings, oldest first. Only template holes may be renamed.
    locals: Vec<LocalPair<'src>>,
    active: &'a TemplatePair<'a, 'src>,
}

type TemplateHoles<'a> = Option<(&'a [&'a str], &'a [&'a str])>;

#[derive(PartialEq, Eq)]
enum UnionKey<'a, 'src> {
    Constructor(DefinitionId<'src>),
    Local(usize, &'a [&'src str]),
}

fn same_template_binder(left: Binder<'_>, right: Binder<'_>, holes: TemplateHoles<'_>) -> bool {
    match holes {
        Some((l, r)) => {
            left.fixity == right.fixity
                && l.iter().position(|n| *n == left.name) == r.iter().position(|n| *n == right.name)
        }
        None => left == right,
    }
}

// A chain of field selections on a free name is a qualified reference. A
// selection on a local or computed operand is syntax, not a field to force.
fn expr_path<'src>(expr: &Expr<'src>) -> Option<PattPath<'src>> {
    match expr {
        Expr::Var(name) => Some((*name).into()),
        Expr::Eval(Eval {
            operand,
            field: Some(field),
        }) => {
            let mut path = expr_path(&operand.value)?;
            path.fields.push(field.value);
            Some(path)
        }
        _ => None,
    }
}

impl<'src> TemplateComparison<'_, 'src> {
    fn union_key<'a>(
        &self,
        path: &'a PattPath<'src>,
        span: Span,
        left: bool,
    ) -> Result<Option<UnionKey<'a, 'src>>, Diagnostic> {
        let local = self
            .locals
            .iter()
            .rposition(|&(a, b)| Some(path.root) == if left { a } else { b });
        // A constructor mentioned inside a guard can refer to a local that
        // won't have a value until the guard runs. Compare its lexical path.
        let key = match local {
            Some(index) => UnionKey::Local(index, &path.fields),
            None => UnionKey::Constructor(require_union_constructor(
                path,
                span,
                if left { self.left } else { self.right },
            )?),
        };
        Ok(Some(key))
    }

    fn paths(
        &self,
        a: &PattPath<'src>,
        b: &PattPath<'src>,
        spans: (Span, Span),
        compare: impl FnOnce(&Value<'src>, &Value<'src>) -> Result<bool, Diagnostic>,
    ) -> Result<bool, Diagnostic> {
        let l = self.locals.iter().rposition(|(n, _)| *n == Some(a.root));
        let r = self.locals.iter().rposition(|(_, n)| *n == Some(b.root));
        if l.is_some() || r.is_some() {
            return Ok(l == r && a.fields == b.fields);
        }

        let a = resolve_path(a, self.left, spans.0)?
            .ok_or_else(|| Diagnostic::new(spans.0, format!("Variable `{a}` not found")))?;
        let b = resolve_path(b, self.right, spans.1)?
            .ok_or_else(|| Diagnostic::new(spans.1, format!("Variable `{b}` not found")))?;
        compare(&a, &b)
    }

    fn tags(
        &self,
        a: &TemplateTag<'src>,
        b: &TemplateTag<'src>,
        spans: (Span, Span),
    ) -> Result<bool, Diagnostic> {
        let (named, inline, left) = match (a, b) {
            (TemplateTag::Named(a), TemplateTag::Named(b)) => {
                return self.paths(a, b, spans, |a, b| compare_tags(a, b, Some(self.active)));
            }
            (TemplateTag::Inline(a), TemplateTag::Inline(b)) => return self.template(a, b),
            (TemplateTag::Named(named), TemplateTag::Inline(inline)) => (named, inline, true),
            (TemplateTag::Inline(inline), TemplateTag::Named(named)) => (named, inline, false),
        };

        // A local tag has no value until the enclosing guard runs.
        if self
            .locals
            .iter()
            .any(|&(a, b)| Some(named.root) == if left { a } else { b })
        {
            return Ok(false);
        }

        let (env, span, inline_scope) = if left {
            (self.left, spans.0, &self.active.right.scope)
        } else {
            (self.right, spans.1, &self.active.left.scope)
        };
        let named = resolve_path(named, env, span)?
            .ok_or_else(|| Diagnostic::new(span, format!("Variable `{named}` not found")))?;
        let Value::Template(named) = named.as_ref() else {
            return Ok(false);
        };

        // Use the enclosing template's scope identity for recursive comparisons.
        let inline = TemplateValue {
            template: Rc::clone(inline),
            scope: inline_scope.clone(),
        };

        // The named tag brings its own scope. Keep lexical bindings only on
        // the inline side, so it cannot fall back to a shadowed capture.
        let locals: Vec<_> = self
            .locals
            .iter()
            .filter_map(|&(a, b)| {
                if left {
                    b.map(|b| (None, Some(b)))
                } else {
                    a.map(|a| (Some(a), None))
                }
            })
            .collect();

        let (a, b) = if left {
            (named, &inline)
        } else {
            (&inline, named)
        };
        compare_templates_with_locals(a, b, Some(self.active), &locals)
    }

    fn template(
        &self,
        a: &Template<'src, Expr<'src>>,
        b: &Template<'src, Expr<'src>>,
    ) -> Result<bool, Diagnostic> {
        if a.params.len() != b.params.len()
            || a.guard.is_some() != b.guard.is_some()
            || !self.pattern(&a.pattern, &b.pattern, Some((&a.params, &b.params)))?
        {
            return Ok(false);
        }

        compare_optional(&a.guard, &b.guard, |l, r| {
            let mut scope = self.clone();
            scope.locals.extend(
                a.params
                    .iter()
                    .zip(&b.params)
                    .map(|(&a, &b)| (Some(a), Some(b))),
            );
            scope.expr(l, r)
        })
    }

    fn pattern(
        &self,
        a: &Spanned<Patt<'src>>,
        b: &Spanned<Patt<'src>>,
        holes: TemplateHoles<'_>,
    ) -> Result<bool, Diagnostic> {
        self.pattern_branch(a, b, holes, false)
    }

    fn pattern_branch(
        &self,
        a: &Spanned<Patt<'src>>,
        b: &Spanned<Patt<'src>>,
        holes: TemplateHoles<'_>,
        constructor_checked: bool,
    ) -> Result<bool, Diagnostic> {
        let spans = (a.span, b.span);
        let child = |a: &Spanned<Patt<'src>>, b: &Spanned<Patt<'src>>| self.pattern(a, b, holes);

        Ok(match (&a.value, &b.value) {
            (Patt::Var(a), Patt::Var(b)) => same_template_binder(*a, *b, holes),
            (Patt::Wildcard, Patt::Wildcard) | (Patt::Rest, Patt::Rest) => true,
            (Patt::Lit(a), Patt::Lit(b)) => compare_captured_values(a, b, Some(self.active))?,
            (Patt::Str(a), Patt::Str(b)) => a == b,
            (Patt::Alias(a), Patt::Alias(b)) => {
                same_template_binder(a.binder.value, b.binder.value, holes)
                    && self.pattern_branch(&a.patt, &b.patt, holes, constructor_checked)?
            }
            (Patt::Tuple(a), Patt::Tuple(b))
            | (Patt::Array(a), Patt::Array(b))
            | (Patt::Or(a), Patt::Or(b))
            | (Patt::FnSignature(a), Patt::FnSignature(b)) => compare_pairs(a, b, child)?,
            (Patt::Union(a), Patt::Union(b)) => compare_unions(
                a,
                b,
                |path, span| self.union_key(path, span, true),
                |path, span| self.union_key(path, span, false),
                |a, b| self.pattern_branch(a, b, holes, true),
            )?,
            (Patt::FnName(a), Patt::FnName(b)) => {
                self.paths(a, b, spans, |a, b| Ok(same_constructor(a, b)))?
            }
            (Patt::ModName(a), Patt::ModName(b)) => {
                self.paths(a, b, spans, |a, b| Ok(same_module(a, b)))?
            }
            (Patt::Members(x, a), Patt::Members(y, b)) => {
                x == y
                    && a.rest == b.rest
                    && compare_pairs(&a.fields, &b.fields, |(n, a), (m, b)| {
                        Ok(n == m && child(a, b)?)
                    })?
            }
            (Patt::TemplateTag(a), Patt::TemplateTag(b)) => self.tags(a, b, spans)?,
            (Patt::Struct(a), Patt::Struct(b)) => {
                (constructor_checked
                    || compare_optional(&a.path, &b.path, |a, b| {
                        self.paths(a, b, spans, |a, b| match (a, b) {
                            (Value::Template(a), Value::Template(b)) => {
                                compare_templates(a, b, Some(self.active))
                            }
                            _ => Ok(same_constructor(a, b)),
                        })
                    })?)
                    && compare_pairs(&a.args.value, &b.args.value, child)?
                    && compare_optional(&a.members, &b.members, |a, b| {
                        Ok(a.rest == b.rest
                            && compare_pairs(&a.fields, &b.fields, |(n, a), (m, b)| {
                                Ok(n == m && child(a, b)?)
                            })?)
                    })?
            }
            _ => false,
        })
    }

    fn introduce(&mut self, patt: &Patt<'src>) {
        patt.visit_binders(&mut |b| self.locals.push((Some(b.name), Some(b.name))));
    }

    fn function(
        &self,
        a: &FnExpr<'src, Rc<Spanned<Expr<'src>>>>,
        b: &FnExpr<'src, Rc<Spanned<Expr<'src>>>>,
    ) -> Result<bool, Diagnostic> {
        let mut scope = self.clone();
        if a.self_name != b.self_name
            || !compare_pairs(&a.params.value, &b.params.value, |l, r| {
                let same = scope.pattern(l, r, None)?;
                scope.introduce(&l.value);
                Ok(same)
            })?
        {
            return Ok(false);
        }

        if a.self_name.is_some() {
            scope.locals.push((a.self_name, b.self_name));
        }
        scope.expr(&a.body, &b.body)
    }

    fn expr(&self, a: &Spanned<Expr<'src>>, b: &Spanned<Expr<'src>>) -> Result<bool, Diagnostic> {
        if let (Some(l), Some(r)) = (expr_path(&a.value), expr_path(&b.value)) {
            return self.paths(&l, &r, (a.span, b.span), |a, b| {
                compare_captured_values(a, b, Some(self.active))
            });
        }

        Ok(match (&a.value, &b.value) {
            (Expr::Lit(a), Expr::Lit(b)) => compare_captured_values(a, b, Some(self.active))?,
            (Expr::Str(a), Expr::Str(b)) => a == b,
            (Expr::Template(a), Expr::Template(b)) => self.template(a, b)?,
            (Expr::Tuple(a), Expr::Tuple(b)) | (Expr::Array(a), Expr::Array(b)) => {
                compare_pairs(a, b, |a, b| self.expr(a, b))?
            }
            (Expr::Call(a), Expr::Call(b)) => {
                a.origin == b.origin
                    && self.expr(&a.callee, &b.callee)?
                    && compare_pairs(&a.args.value, &b.args.value, |a, b| self.expr(a, b))?
            }
            (Expr::Eval(a), Expr::Eval(b)) => {
                a.field.spanless_eq(&b.field) && self.expr(&a.operand, &b.operand)?
            }
            (Expr::Scope(a), Expr::Scope(b)) => self.expr(a, b)?,
            (Expr::Mod(a), Expr::Mod(b)) => self.expr(a, b)?,
            (Expr::Fn(a), Expr::Fn(b)) => self.function(a, b)?,
            (Expr::If(a), Expr::If(b)) => {
                self.expr(&a.condition, &b.condition)?
                    && self.expr(&a.then_branch, &b.then_branch)?
                    && self.expr(&a.else_branch, &b.else_branch)?
            }
            (Expr::Case(a), Expr::Case(b)) => {
                self.expr(&a.scrutinee, &b.scrutinee)?
                    && compare_pairs(&a.arms.value, &b.arms.value, |a, b| {
                        if !self.pattern(&a.patt, &b.patt, None)? {
                            return Ok(false);
                        }
                        let mut scope = self.clone();
                        scope.introduce(&a.patt.value);
                        Ok(
                            compare_optional(&a.guard, &b.guard, |a, b| scope.expr(a, b))?
                                && scope.expr(&a.body, &b.body)?,
                        )
                    })?
            }
            (Expr::Let(a), Expr::Let(b)) => {
                if !self.pattern(&a.patt, &b.patt, None)? {
                    return Ok(false);
                }
                let mut scope = self.clone();
                scope.introduce(&a.patt.value);
                let recursive =
                    matches!((&a.patt.value, &a.init.value), (Patt::Var(_), Expr::Fn(_)));
                let init_scope = if recursive { &scope } else { self };
                init_scope.expr(&a.init, &b.init)? && scope.expr(&a.body, &b.body)?
            }
            (Expr::LetRec(a), Expr::LetRec(b)) => {
                let mut scope = self.clone();
                compare_pairs(&a.bindings, &b.bindings, |a, b| {
                    scope
                        .locals
                        .push((Some(a.binder.value.name), Some(b.binder.value.name)));
                    Ok(a.binder.value == b.binder.value)
                })? && compare_pairs(&a.bindings, &b.bindings, |a, b| {
                    scope.expr(&a.init, &b.init)
                })? && scope.expr(&a.body, &b.body)?
            }
            (Expr::Builtin(a), Expr::Builtin(b)) => std::ptr::fn_addr_eq(*a, *b),
            _ => false,
        })
    }
}
