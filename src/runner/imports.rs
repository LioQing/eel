use std::{
    cell::{Cell, OnceCell, RefCell},
    collections::{HashMap, HashSet},
    fs, io,
    path::{Path, PathBuf},
    rc::{Rc, Weak},
};

use chumsky::prelude::*;

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic, fixity, interp, parse};

use super::{
    bundled::{BundledId, PreludeScope},
    io_action::IoConstructors,
    source::{Source, SourceMap, SourceOrigin},
};

pub struct Imports<'src> {
    io_constructors: Option<IoConstructors<'src>>,
    modules: HashMap<SourceOrigin, Rc<Module<'src>>>,
    pending: Vec<SourceOrigin>,
    resolved_paths: HashMap<PathBuf, SourceOrigin>,
}

struct Module<'src> {
    definition: Rc<ModuleDef<'src>>,
    imports: Vec<Spanned<Import<'src>>>,
    body: RefCell<Option<Spanned<SyntaxExpr<'src>>>>,
    body_span: Span,
    imported_at: Option<Span>,
    children: OnceCell<HashMap<&'src str, Weak<Module<'src>>>>,
}

impl<'src> Module<'src> {
    fn reference(&self) -> ModuleRef<'src> {
        ModuleRef::Imported(Rc::downgrade(&self.definition))
    }

    fn value(&self) -> ValueRef<'src> {
        ValueRef::new(Value::Definition(Definition::Module(self.reference())))
    }

    fn symbol(&self, name: Spanned<&'src str>) -> ValueRef<'src> {
        ValueRef::new(Value::Import(ImportedSymbol {
            module: self.reference(),
            name,
        }))
    }
}

enum ResolvedImport<'src> {
    Namespace(Spanned<&'src str>, Rc<Module<'src>>),
    Symbol {
        name: Spanned<&'src str>,
        binding: &'src str,
        module: Rc<Module<'src>>,
        fixity: Option<Fixity>,
    },
}

fn imported_value<'src>(
    module: &Module<'src>,
    name: Spanned<&'src str>,
) -> Result<ValueRef<'src>, Diagnostic> {
    let env = interp::module_bindings(&module.definition, name.span)
        .map_err(|error| error.with_related(name.span, "Imported here"))?;
    Ok(env[name.value].clone())
}

// Only path resolution can recurse while linking. An ordinary back edge to a
// parsed module is fine, but a child path must ultimately name a real namespace.
type ActivePaths<'src> = HashSet<(usize, &'src str)>;

struct ImportScope<'src> {
    env: Env<'src>,
    specs: Vec<OpSpec<'src>>,
    namespaces: HashMap<&'src str, Weak<Module<'src>>>,
}

impl<'src> ImportScope<'src> {
    fn new(env: Env<'src>, specs: Vec<OpSpec<'src>>) -> Self {
        Self {
            env,
            specs,
            namespaces: HashMap::new(),
        }
    }

    fn bind(&mut self, name: &'src str, fixity: Option<Fixity>, value: ValueRef<'src>) {
        self.env.insert_mut(name, value);
        self.specs.push(Binder { name, fixity }.into());
        self.namespaces.remove(name);
    }

    fn install(&mut self, import: ResolvedImport<'src>, eager: bool) -> Result<(), Diagnostic> {
        match import {
            ResolvedImport::Namespace(name, module) => {
                self.bind(name.value, None, module.value());
                self.namespaces.insert(name.value, Rc::downgrade(&module));
            }
            ResolvedImport::Symbol {
                name,
                binding,
                module,
                fixity,
            } => {
                let value = if eager {
                    imported_value(&module, name)?
                } else {
                    module.symbol(name)
                };
                self.bind(binding, fixity, value);
            }
        }
        Ok(())
    }
}

impl<'src> Imports<'src> {
    pub fn new() -> Self {
        Self {
            io_constructors: None,
            modules: HashMap::new(),
            pending: Vec::new(),
            resolved_paths: HashMap::new(),
        }
    }

    pub fn initial_scope(
        &mut self,
        sources: &mut SourceMap<'src>,
        prelude_at: Option<Span>,
    ) -> Result<(Env<'src>, Vec<OpSpec<'src>>), Diagnostic> {
        let scope = self.scope_with_prelude(sources, prelude_at, PreludeScope::Full);
        let scope = self.finish_link(sources, scope)?;
        self.setup_io(sources, prelude_at)?;
        Ok(scope)
    }

    fn setup_io(
        &mut self,
        sources: &mut SourceMap<'src>,
        at: Option<Span>,
    ) -> Result<(), Diagnostic> {
        let modules = self
            .load_bundled(sources, BundledId::Io, at)
            .and_then(|io| {
                self.load_bundled(sources, BundledId::Opt, at)
                    .map(|opt| (io, opt))
            });
        let (io, opt) = self.finish_link(sources, modules)?;
        self.io_constructors = Some(IoConstructors::from_bindings(
            interp::module_bindings(&io.definition, io.body_span)?,
            interp::module_bindings(&opt.definition, opt.body_span)?,
            io.body_span,
        )?);
        Ok(())
    }

    pub fn entry(
        &mut self,
        sources: &mut SourceMap<'src>,
        origin: SourceOrigin,
        name: String,
        unit: WithImports<'src, Spanned<SyntaxExpr<'src>>>,
    ) -> Result<(Spanned<Expr<'src>>, Env<'src>), Diagnostic> {
        // The entry file can itself be imported. Register its parsed body
        // before resolving any paths so it shares the same constructor IDs.
        let module = self.register_module(origin, name, unit, None);
        let resolved = self.resolve_imports(sources, &module.imports);
        let resolved = self.finish_link(sources, resolved)?;
        self.setup_io(sources, Some(module.body_span))?;
        for import in resolved {
            if let ResolvedImport::Symbol { name, module, .. } = import {
                imported_value(&module, name)?;
            }
        }
        // Entry scripts share initialized declarations with any cyclic imports,
        // but only the runner evaluates the script's result.
        let definition = &module.definition;
        let mut tail = definition.structure().body.as_ref();
        let env = interp::module_bindings(definition, tail.span)?;
        loop {
            tail = match &tail.value {
                Expr::Let(binding) => &binding.body,
                Expr::LetRec(group) => &group.body,
                _ => return Ok((tail.clone(), env.clone())),
            };
        }
    }

    fn scope_with_prelude(
        &mut self,
        sources: &mut SourceMap<'src>,
        prelude_at: Option<Span>,
        prelude: PreludeScope,
    ) -> Result<(Env<'src>, Vec<OpSpec<'src>>), Diagnostic> {
        let mut scope = ImportScope::new(builtin::env(), Vec::new());
        if !matches!(prelude, PreludeScope::None) {
            let module = self.load_bundled(sources, BundledId::Ops, prelude_at)?;
            let span = prelude_at.unwrap_or(module.body_span);
            for (&name, &fixity) in &module.definition.exports {
                if fixity.is_some() {
                    scope.bind(name, fixity, module.symbol(Spanned::new(name, span)));
                }
            }
        }
        if matches!(prelude, PreludeScope::Full) {
            let module = self.load_bundled(sources, BundledId::Fmt, prelude_at)?;
            let span = prelude_at.unwrap_or(module.body_span);
            scope.bind(
                "$",
                module.definition.exports["$"],
                module.symbol(Spanned::new("$", span)),
            );
        }

        // Literal syntax uses bundled constructors independently of imports.
        for (id, (key, name)) in BundledId::literal_constructors() {
            let module = self.load_bundled(sources, id, prelude_at)?;
            let span = prelude_at.unwrap_or(module.body_span);
            scope
                .env
                .insert_mut(key, module.symbol(Spanned::new(name, span)));
        }
        // Primitive constructors and methods work even without a public prelude.
        let module = self.load_bundled(sources, BundledId::Prim, prelude_at)?;
        let span = prelude_at.unwrap_or(module.body_span);
        for (ty, key, name) in builtin::prim::METHOD_FACTORIES {
            let ctor = ty.constructor_name();
            scope
                .env
                .insert_mut(ctor, module.symbol(Spanned::new(ctor, span)));
            scope
                .env
                .insert_mut(key, module.symbol(Spanned::new(name, span)));
        }
        Ok((scope.env, scope.specs))
    }

    pub fn io_constructors(&self) -> IoConstructors<'src> {
        self.io_constructors
            .clone()
            .expect("the runner sets up the IO constructors")
    }

    pub fn install(
        &mut self,
        sources: &mut SourceMap<'src>,
        imports: Vec<Spanned<Import<'src>>>,
        env: Env<'src>,
        specs: Vec<OpSpec<'src>>,
    ) -> Result<(Env<'src>, Vec<OpSpec<'src>>), Diagnostic> {
        let resolved = self.resolve_imports(sources, &imports);
        let resolved = self.finish_link(sources, resolved)?;
        let mut scope = ImportScope::new(env, specs);
        for import in resolved {
            scope.install(import, true)?;
        }
        Ok((scope.env, scope.specs))
    }

    fn resolve_imports(
        &mut self,
        sources: &mut SourceMap<'src>,
        imports: &[Spanned<Import<'src>>],
    ) -> Result<Vec<ResolvedImport<'src>>, Diagnostic> {
        let mut resolved = Vec::new();
        let mut active = ActivePaths::new();
        for import in imports {
            resolved.push(self.resolve_import(sources, import, &mut active)?);
        }
        Ok(resolved)
    }

    fn resolve_import(
        &mut self,
        sources: &mut SourceMap<'src>,
        import: &Spanned<Import<'src>>,
        active: &mut ActivePaths<'src>,
    ) -> Result<ResolvedImport<'src>, Diagnostic> {
        let Import { root, tail, member } = &import.value;
        let mut module = self.load(sources, root.value, import.span)?;
        let (parents, last) = if member.is_none() {
            tail.split_last()
                .map_or((tail.as_slice(), None), |(last, parents)| {
                    (parents, Some(last))
                })
        } else {
            (tail.as_slice(), None)
        };

        for &part in parents {
            module = self.child(sources, &module, part, active)?.ok_or_else(|| {
                module.definition.diagnostic(
                    part.span,
                    format!(
                        "Module `{}` has no submodule `{}`",
                        module.definition.path, part.value
                    ),
                )
            })?;
        }

        let binding = import.value.binding();
        let name = if let Some(member) = member {
            match member.target {
                ImportTarget::Namespace => return Ok(ResolvedImport::Namespace(binding, module)),
                ImportTarget::Symbol(name) => name,
            }
        } else if let Some(&last) = last {
            if let Some(child) = self.child(sources, &module, last, active)? {
                return Ok(ResolvedImport::Namespace(binding, child));
            }
            last
        } else {
            return Ok(ResolvedImport::Namespace(binding, module));
        };

        let fixity = module
            .definition
            .exports
            .get(name.value)
            .copied()
            .ok_or_else(|| {
                module.definition.diagnostic(
                    name.span,
                    format!(
                        "Module `{}` does not export `{}`",
                        module.definition.path, name.value
                    ),
                )
            })?;
        Ok(ResolvedImport::Symbol {
            name,
            binding: binding.value,
            module,
            fixity,
        })
    }

    fn child(
        &mut self,
        sources: &mut SourceMap<'src>,
        module: &Module<'src>,
        name: Spanned<&'src str>,
        active: &mut ActivePaths<'src>,
    ) -> Result<Option<Rc<Module<'src>>>, Diagnostic> {
        if let Some(children) = module.children.get() {
            return Ok(children.get(name.value).and_then(Weak::upgrade));
        }
        if module.definition.exports.contains_key(name.value) {
            return Ok(None);
        }

        // The last explicit import of this name wins, even if it is a symbol.
        // Prelude names never contribute children.
        let Some(import) = module
            .imports
            .iter()
            .rev()
            .find(|import| import.value.binding().value == name.value)
        else {
            return Ok(None);
        };
        if let Some(ImportMember {
            target: ImportTarget::Symbol(_),
            ..
        }) = import.value.member
        {
            return Ok(None);
        }
        let key = (module.body_span.start, name.value);
        if !active.insert(key) {
            return Err(module.definition.diagnostic(
                name.span,
                format!(
                    "Circular submodule path for `{}` in module `{}`",
                    name.value, module.definition.path
                ),
            ));
        }
        let result = self.resolve_import(sources, import, active);
        active.remove(&key);
        Ok(match result? {
            ResolvedImport::Namespace(_, child) => Some(child),
            ResolvedImport::Symbol { .. } => None,
        })
    }

    fn load(
        &mut self,
        sources: &mut SourceMap<'src>,
        name: &str,
        span: Span,
    ) -> Result<Rc<Module<'src>>, Diagnostic> {
        if name == "std" {
            return self.load_bundled(sources, BundledId::Root, Some(span));
        }

        // A bundled module never resolves a child on the local filesystem.
        let directory = match sources.origin(span) {
            SourceOrigin::Bundled(id) => {
                let path = id.module().path;
                let (directory, _) = path.rsplit_once('/').unwrap();
                let id = BundledId::find(directory, name).ok_or_else(|| {
                    Diagnostic::new(span, format!("Unknown bundled module `{directory}/{name}`"))
                })?;
                return self.load_bundled(sources, id, Some(span));
            }
            SourceOrigin::File(path) => path.parent().unwrap_or_else(|| Path::new("")),
            SourceOrigin::Repl => Path::new(""),
        };

        let base = directory.join(name);
        if let Some(origin) = self.resolved_paths.get(&base) {
            return Ok(Rc::clone(&self.modules[origin]));
        }

        let file = base.with_extension("eel");
        let index = base.join("mod.eel");
        let requested = match (is_module_file(&file, span)?, is_module_file(&index, span)?) {
            (true, false) => file,
            (false, true) => index,
            (false, false) => {
                return Err(Diagnostic::new(
                    span,
                    format!(
                        "Module `{name}` not found: expected `{}` or `{}`",
                        file.display(),
                        index.display()
                    ),
                ));
            }
            (true, true) => {
                return Err(Diagnostic::new(
                    span,
                    format!(
                        "Ambiguous module `{name}`: both `{}` and `{}` exist",
                        file.display(),
                        index.display()
                    ),
                ));
            }
        };

        let read_error = |error| {
            Diagnostic::new(
                span,
                format!("Failed to read module `{}`: {error}", requested.display()),
            )
        };

        let canonical = fs::canonicalize(&requested).map_err(read_error)?;
        let origin = SourceOrigin::File(canonical.clone());
        let module = self.load_source(
            sources,
            origin.clone(),
            requested.to_string_lossy().into_owned(),
            Some(span),
            || fs::read_to_string(&canonical).map_err(read_error),
        )?;

        self.resolved_paths.insert(base, origin);
        Ok(module)
    }

    fn load_bundled(
        &mut self,
        sources: &mut SourceMap<'src>,
        id: BundledId,
        imported_at: Option<Span>,
    ) -> Result<Rc<Module<'src>>, Diagnostic> {
        let bundled = id.module();
        self.load_source(
            sources,
            SourceOrigin::Bundled(id),
            bundled.path.into(),
            imported_at,
            || Ok(bundled.text.into()),
        )
    }

    fn load_source(
        &mut self,
        sources: &mut SourceMap<'src>,
        origin: SourceOrigin,
        name: String,
        imported_at: Option<Span>,
        read: impl FnOnce() -> Result<String, Diagnostic>,
    ) -> Result<Rc<Module<'src>>, Diagnostic> {
        if let Some(module) = self.modules.get(&origin) {
            return Ok(Rc::clone(module));
        }

        let source = sources.add(name.clone(), origin.clone(), read()?);
        let unit = parse_module(source).map_err(|error| imported_here(error, imported_at))?;
        Ok(self.register_module(origin, name, unit, imported_at))
    }

    fn register_module(
        &mut self,
        origin: SourceOrigin,
        name: String,
        unit: WithImports<'src, Spanned<SyntaxExpr<'src>>>,
        imported_at: Option<Span>,
    ) -> Rc<Module<'src>> {
        let start = unit
            .imports
            .first()
            .map_or(unit.body.span.start, |import| import.span.start);
        let module = Rc::new(Module {
            definition: Rc::new(ModuleDef {
                group: Weak::new(),
                path: name,
                definition_span: (start..start).into(),
                exports: exported_bindings(&unit.body),
                structure: OnceCell::new(),
                bindings: OnceCell::new(),
                initializing: Cell::new(false),
            }),
            imports: unit.imports,
            body_span: unit.body.span,
            body: RefCell::new(Some(unit.body)),
            imported_at,
            children: OnceCell::new(),
        });
        self.pending.push(origin.clone());
        self.modules.insert(origin, Rc::clone(&module));
        module
    }

    fn finish_link<T>(
        &mut self,
        sources: &mut SourceMap<'src>,
        result: Result<T, Diagnostic>,
    ) -> Result<T, Diagnostic> {
        let result = result.and_then(|value| {
            // Linking can discover more modules. None of their values are
            // evaluated until every import path and fixity has been resolved.
            let mut next = 0;
            while let Some(origin) = self.pending.get(next).cloned() {
                let module = Rc::clone(&self.modules[&origin]);
                self.link_module(sources, origin, &module)
                    .map_err(|error| self.with_import_trace(sources, error, module.imported_at))?;
                next += 1;
            }
            Ok(value)
        });
        if result.is_err() {
            // In particular, do not leave partially linked modules in a REPL.
            for origin in self.pending.drain(..) {
                self.modules.remove(&origin);
            }
            self.resolved_paths
                .retain(|_, origin| self.modules.contains_key(origin));
        } else {
            self.pending.clear();
        }
        result
    }

    fn with_import_trace(
        &self,
        sources: &SourceMap<'src>,
        mut error: Diagnostic,
        mut imported_at: Option<Span>,
    ) -> Diagnostic {
        // First-discovery sites point to older sources even when the actual
        // import graph has cycles.
        while let Some(span) = imported_at {
            error = error.with_related(span, "Imported here");
            imported_at = self
                .modules
                .get(sources.origin(span))
                .and_then(|parent| parent.imported_at);
        }
        error
    }

    fn link_module(
        &mut self,
        sources: &mut SourceMap<'src>,
        origin: SourceOrigin,
        module: &Module<'src>,
    ) -> Result<(), Diagnostic> {
        let bundled = match origin {
            SourceOrigin::Bundled(id) => Some(id.module()),
            _ => None,
        };
        let prelude = bundled.map_or(PreludeScope::Full, |module| module.prelude_scope);
        let (mut env, specs) = self.scope_with_prelude(sources, Some(module.body_span), prelude)?;
        if let Some(install) = bundled.and_then(|module| module.install_intrinsics) {
            install(&mut env);
        }

        let mut scope = ImportScope::new(env, specs);
        for import in self.resolve_imports(sources, &module.imports)? {
            scope.install(import, false)?;
        }
        let syntax = module
            .body
            .borrow_mut()
            .take()
            .expect("each module is linked once");
        let tail = SyntaxExpr::module_tail(&syntax);
        if module.imported_at.is_some()
            && !matches!(
                tail.value,
                SyntaxExpr::Atom(Expr::Lit(Value::Prim(Prim::Unit)))
            )
        {
            return Err(module.definition.diagnostic(
                tail.span,
                format!(
                    "Module `{}` must end with `unit` or an omitted tail",
                    module.definition.path
                ),
            ));
        }
        let mut body = fixity::resolve(syntax, &scope.specs);
        if let Some(prepare) = bundled.and_then(|module| module.prepare_body) {
            prepare(&mut body.value);
        }

        scope
            .namespaces
            .retain(|name, _| !module.definition.exports.contains_key(name));
        let initial_fields = scope.namespaces.keys().copied().collect();
        module.children.get_or_init(|| scope.namespaces);
        if bundled.is_some() {
            scope
                .env
                .insert_mut("bundled methods", ValueRef::new(Value::Prim(Prim::Unit)));
        }
        module.definition.structure.get_or_init(|| Struct {
            methods: None,
            self_alias: None,
            ctor: DefinitionId::Module((body.span.start..body.span.start).into()),
            name: None,
            body: Rc::new(body),
            args: Rc::default(),
            applied_env: scope.env,
            initial_fields,
        });
        Ok(())
    }
}

fn imported_here(error: Diagnostic, span: Option<Span>) -> Diagnostic {
    match span {
        Some(span) => error.with_related(span, "Imported here"),
        None => error,
    }
}

fn is_module_file(path: &Path, span: Span) -> Result<bool, Diagnostic> {
    match fs::metadata(path) {
        Ok(metadata) => Ok(metadata.is_file()),
        Err(error)
            if matches!(
                error.kind(),
                io::ErrorKind::NotFound | io::ErrorKind::NotADirectory
            ) =>
        {
            Ok(false)
        }
        Err(error) => Err(Diagnostic::new(
            span,
            format!("Failed to inspect module `{}`: {error}", path.display()),
        )),
    }
}

fn parse_module<'src>(
    source: &Source<'src>,
) -> Result<WithImports<'src, Spanned<SyntaxExpr<'src>>>, Diagnostic> {
    let tokens = source
        .lex()
        .map_err(|errors| errors.into_iter().next().unwrap())?;
    let (expr, _) = parse::expr_and_item_parsers();
    let eof = source.eof();

    parse::with_imports(expr.map(Some).or(end().to(None)))
        .try_map(|unit, _| {
            let body = match unit.body {
                Some(body) => body,
                None if !unit.imports.is_empty() => {
                    Spanned::new(SyntaxExpr::Atom(Expr::Lit(Value::Prim(Prim::Unit))), eof)
                }
                None => return Err(Rich::custom(eof, "Expected a module body or import")),
            };
            Ok(WithImports {
                imports: unit.imports,
                body,
            })
        })
        .parse(tokens.as_slice().map(eof, Spanned::as_parts))
        .into_result()
        .map_err(|errors| {
            parse::diagnostics(&tokens, eof, errors)
                .into_iter()
                .next()
                .unwrap()
        })
}

fn exported_bindings<'src>(
    mut expr: &Spanned<SyntaxExpr<'src>>,
) -> HashMap<&'src str, Option<Fixity>> {
    let mut exports = HashMap::new();
    loop {
        expr = match &expr.value {
            SyntaxExpr::Let(Let { patt, body, .. }) => {
                patt.value.visit_binders(&mut |binder| {
                    exports.insert(binder.name, binder.fixity);
                });
                body
            }
            SyntaxExpr::LetRec(LetRec { bindings, body }) => {
                exports.extend(bindings.iter().map(|binding| {
                    let Binder { name, fixity } = binding.binder.value;
                    (name, fixity)
                }));
                body
            }
            _ => return exports,
        };
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn bundled_modules_get_their_declared_prelude() {
        let arena = typed_arena::Arena::new();
        let mut sources = SourceMap::new(&arena);
        let mut imports = Imports::new();

        // Load consumers first so the check covers bootstrapping, not only
        // the scopes of modules that were already loaded by the prelude.
        for (id, operators, formatting) in [
            (BundledId::Res, true, true),
            (BundledId::Array, true, false),
            (BundledId::Str, true, false),
            (BundledId::Tuple, true, false),
            (BundledId::Opt, true, false),
            (BundledId::Io, false, false),
            (BundledId::Ops, false, false),
            (BundledId::Prim, false, false),
        ] {
            let module = imports.load_bundled(&mut sources, id, None).unwrap();
            imports.finish_link(&mut sources, Ok(())).unwrap();
            let env = &module.definition.structure().applied_env;
            let path = id.module().path;
            assert_eq!(env.get("+").is_some(), operators, "{path}: +");
            assert_eq!(env.get("$").is_some(), formatting, "{path}: $");
            for (_, (key, _)) in BundledId::literal_constructors() {
                assert!(
                    matches!(env[key].as_ref(), Value::Import(_)),
                    "{path}: {key}"
                );
            }
            for (_, key, _) in builtin::prim::METHOD_FACTORIES {
                assert!(
                    matches!(env[key].as_ref(), Value::Import(_)),
                    "{path}: {key}"
                );
            }
        }
    }
}
