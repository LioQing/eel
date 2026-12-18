use super::*;
use std::collections::HashSet;

// Over-approximate references (including shadowed locals). Missing a reference
// would change lexical scope; extra references just bind an unused method.
fn references<'s>(expr: &Expr<'s>, names: &mut HashSet<&'s str>) {
    match expr {
        Expr::Var(name) => {
            names.insert(name);
        }
        Expr::Tuple(xs) | Expr::Array(xs) => {
            for x in xs {
                references(&x.value, names);
            }
        }
        Expr::Call(call) => {
            references(&call.callee.value, names);
            for arg in &call.args.value {
                references(&arg.value, names);
            }
        }
        Expr::Eval(e) => references(&e.operand.value, names),
        Expr::Scope(body) => references(&body.value, names),
        Expr::Mod(body) => references(&body.value, names),
        Expr::Fn(f) => {
            for p in &f.params.value {
                pattern(&p.value, names);
            }
            references(&f.body.value, names);
        }
        Expr::If(i) => {
            references(&i.condition.value, names);
            references(&i.then_branch.value, names);
            references(&i.else_branch.value, names);
        }
        Expr::Case(c) => {
            references(&c.scrutinee.value, names);
            for arm in &c.arms.value {
                pattern(&arm.patt.value, names);
                if let Some(g) = &arm.guard {
                    references(&g.value, names);
                }
                references(&arm.body.value, names);
            }
        }
        Expr::Let(l) => {
            pattern(&l.patt.value, names);
            references(&l.init.value, names);
            references(&l.body.value, names);
        }
        Expr::LetRec(l) => {
            for b in &l.bindings {
                references(&b.init.value, names);
            }
            references(&l.body.value, names);
        }
        Expr::Template(t) => {
            pattern(&t.pattern.value, names);
            if let Some(g) = &t.guard {
                references(&g.value, names);
            }
        }
        Expr::Err | Expr::Lit(_) | Expr::Str(_) | Expr::Iter(_) | Expr::Builtin(_) => {}
    }
}

fn pattern<'s>(p: &Patt<'s>, names: &mut HashSet<&'s str>) {
    match p {
        Patt::FnName(path) | Patt::ModName(path) | Patt::TemplateTag(TemplateTag::Named(path)) => {
            names.insert(path.root);
        }
        Patt::TemplateTag(TemplateTag::Inline(t)) => references(&Expr::Template(t.clone()), names),
        Patt::Alias(a) => pattern(&a.patt.value, names),
        Patt::Tuple(ps) | Patt::Array(ps) | Patt::Or(ps) | Patt::Union(ps) => {
            for p in ps {
                pattern(&p.value, names);
            }
        }
        Patt::Struct(StructPatt { args, members, .. }) | Patt::FnSignature(args, members) => {
            if let Patt::Struct(StructPatt {
                path: Some(path), ..
            }) = p
            {
                names.insert(path.root);
            }
            for p in &args.value {
                pattern(&p.value, names);
            }
            if let Some(m) = members {
                for (_, p) in &m.fields {
                    pattern(&p.value, names);
                }
            }
        }
        Patt::Members(_, m) => {
            for (_, p) in &m.fields {
                pattern(&p.value, names);
            }
        }
        Patt::Var(_) | Patt::Wildcard | Patt::Rest | Patt::Lit(_) | Patt::Str(_) => {}
    }
}

pub(super) fn table<'s>(mut expr: &Expr<'s>, bundled: bool) -> Option<Rc<MethodTable<'s>>> {
    let mut plans = MethodTable::new();
    let mut fields = HashSet::new();
    let mut order = Vec::new();
    while let Expr::Let(l) = expr {
        expr = &l.body.value;
        let (Patt::Var(b), Expr::Fn(f)) = (&l.patt.value, &l.init.value) else {
            // Only bundled constructors opt into lazy mixins. User initializers
            // must run even when none of their bindings are read.
            if !bundled {
                return None;
            }
            let mut shadowed = false;
            l.patt.value.visit_binders(&mut |b| {
                shadowed |= !fields.insert(b.name);
            });
            if shadowed {
                return None;
            }
            continue;
        };
        if b.fixity.is_some() || fields.contains(b.name) {
            return None;
        }
        let mut needed = HashSet::new();
        references(&l.init.value, &mut needed);
        if needed.intersection(&fields).all(|n| plans.contains_key(n)) {
            for name in needed.intersection(&fields).copied().collect::<Vec<_>>() {
                needed.extend(plans[name].iter().map(|(n, _)| *n));
            }
            let mut plan: Vec<_> = order
                .iter()
                .filter(|(n, _)| needed.contains(n))
                .cloned()
                .collect();
            let method = (b.name, Rc::new(f.clone()));
            order.push(method.clone());
            plan.push(method);
            plans.insert(b.name, plan);
        }
        fields.insert(b.name);
    }
    (!plans.is_empty() && !matches!(expr, Expr::LetRec(_))).then(|| Rc::new(plans))
}
