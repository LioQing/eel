use std::{
    cell::OnceCell,
    collections::{HashMap, HashSet},
    fs, io,
    path::{Path, PathBuf},
    rc::Rc,
};

use chumsky::prelude::*;

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic, fixity, interp, parse};

use super::{
    bundled::{BundledId, PreludeBinding, PreludeScope},
    io_action::IoConstructors,
    source::{Source, SourceMap, SourceOrigin},
};

pub struct Imports<'src> {
    io_constructors: Option<IoConstructors<'src>>,
    modules: HashMap<SourceOrigin, Rc<Module<'src>>>,
    loading: HashSet<SourceOrigin>,
    resolved_paths: HashMap<PathBuf, Rc<Module<'src>>>,
}

struct Module<'src> {
    structure: Struct<'src>,
    children: HashMap<&'src str, Rc<Module<'src>>>,
    exports: HashMap<&'src str, Option<Fixity>>,
    initialized: OnceCell<Env<'src>>,
}

impl<'src> Module<'src> {
    fn bindings(&self) -> Result<&Env<'src>, Diagnostic> {
        if let Some(env) = self.initialized.get() {
            return Ok(env);
        }
        let (env, _) = interp::field_scope(&self.structure)?;
        Ok(self.initialized.get_or_init(|| env))
    }

    fn value(&self) -> Rc<Value<'src>> {
        Rc::new(Value::Struct(self.structure.clone()))
    }
}

struct ImportScope<'src> {
    env: Env<'src>,
    specs: Vec<OpSpec<'src>>,
    namespaces: HashMap<&'src str, Rc<Module<'src>>>,
}

impl<'src> ImportScope<'src> {
    fn new(env: Env<'src>, specs: Vec<OpSpec<'src>>) -> Self {
        Self {
            env,
            specs,
            namespaces: HashMap::new(),
        }
    }

    fn bind(&mut self, name: &'src str, fixity: Option<Fixity>, value: Rc<Value<'src>>) {
        self.env.insert_mut(name, value);
        self.specs.push(Binder { name, fixity }.into());
        self.namespaces.remove(name);
    }

    fn namespace(&mut self, name: &'src str, module: Rc<Module<'src>>) {
        self.bind(name, None, module.value());
        self.namespaces.insert(name, module);
    }

    fn symbol(
        &mut self,
        module: &Module<'src>,
        name: Spanned<&'src str>,
    ) -> Result<(), Diagnostic> {
        let fixity = module.exports.get(name.value).ok_or_else(|| {
            Diagnostic::new(
                name.span,
                format!("Module does not export `{}`", name.value),
            )
        })?;
        let env = module
            .bindings()
            .map_err(|error| error.with_related(name.span, "Imported here"))?;
        self.bind(name.value, *fixity, Rc::clone(&env[name.value]));
        Ok(())
    }
}

impl<'src> Imports<'src> {
    pub fn new() -> Self {
        Self {
            io_constructors: None,
            modules: HashMap::new(),
            loading: HashSet::new(),
            resolved_paths: HashMap::new(),
        }
    }

    pub fn initial_scope(
        &mut self,
        sources: &mut SourceMap<'src>,
        prelude_at: Option<Span>,
    ) -> Result<(Env<'src>, Vec<OpSpec<'src>>), Diagnostic> {
        self.scope_with_prelude(sources, prelude_at, PreludeScope::Full)
    }

    fn scope_with_prelude(
        &mut self,
        sources: &mut SourceMap<'src>,
        prelude_at: Option<Span>,
        prelude: PreludeScope,
    ) -> Result<(Env<'src>, Vec<OpSpec<'src>>), Diagnostic> {
        let mut scope = ImportScope::new(builtin::env(), Vec::new());
        for (id, binding) in prelude.imports() {
            let module = self.load_bundled(sources, id, prelude_at)?;

            if let Some((key, name)) = id.module().literal_constructor {
                scope
                    .env
                    .insert_mut(key, Rc::clone(&module.bindings()?[name]));
            }

            match binding {
                PreludeBinding::Namespace(name) => scope.bind(name, None, module.value()),
                PreludeBinding::Exports => {
                    let bindings = module.bindings()?;
                    for (&name, &fixity) in &module.exports {
                        scope.bind(name, fixity, Rc::clone(&bindings[name]));
                    }
                }
            }
        }
        Ok((scope.env, scope.specs))
    }

    pub fn io_constructors(&self) -> IoConstructors<'src> {
        self.io_constructors
            .expect("the standard prelude loads the IO constructors")
    }

    pub fn install(
        &mut self,
        sources: &mut SourceMap<'src>,
        imports: Vec<Spanned<Import<'src>>>,
        env: Env<'src>,
        specs: Vec<OpSpec<'src>>,
    ) -> Result<(Env<'src>, Vec<OpSpec<'src>>), Diagnostic> {
        let scope = self.import_scope(sources, imports, env, specs)?;
        Ok((scope.env, scope.specs))
    }

    fn import_scope(
        &mut self,
        sources: &mut SourceMap<'src>,
        imports: Vec<Spanned<Import<'src>>>,
        env: Env<'src>,
        specs: Vec<OpSpec<'src>>,
    ) -> Result<ImportScope<'src>, Diagnostic> {
        let mut scope = ImportScope::new(env, specs);

        for Spanned {
            value:
                Import {
                    root,
                    tail,
                    symbols,
                },
            span,
        } in imports
        {
            let mut module = self.load(sources, root.value, span)?;
            let tail = tail.as_slice();
            let (parents, last) = if symbols.is_none() {
                tail.split_last()
                    .map_or((tail, None), |(last, parents)| (parents, Some(last)))
            } else {
                (tail, None)
            };

            for part in parents {
                module = module.children.get(part.value).cloned().ok_or_else(|| {
                    Diagnostic::new(
                        part.span,
                        format!("Module has no submodule `{}`", part.value),
                    )
                })?;
            }

            if let Some(symbols) = symbols {
                for symbol in symbols {
                    scope.symbol(&module, symbol)?;
                }
            } else if let Some(last) = last {
                if let Some(child) = module.children.get(last.value) {
                    scope.namespace(last.value, Rc::clone(child));
                } else {
                    scope.symbol(&module, *last)?;
                }
            } else {
                scope.namespace(root.value, module);
            }
        }

        Ok(scope)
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
        if let Some(module) = self.resolved_paths.get(&base) {
            return Ok(Rc::clone(module));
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
        let module = self.load_source(
            sources,
            SourceOrigin::File(canonical.clone()),
            requested.to_string_lossy().into_owned(),
            Some(span),
            || fs::read_to_string(&canonical).map_err(read_error),
        )?;

        self.resolved_paths.insert(base, Rc::clone(&module));
        Ok(module)
    }

    fn load_bundled(
        &mut self,
        sources: &mut SourceMap<'src>,
        id: BundledId,
        imported_at: Option<Span>,
    ) -> Result<Rc<Module<'src>>, Diagnostic> {
        let bundled = id.module();
        let module = self.load_source(
            sources,
            SourceOrigin::Bundled(id),
            bundled.path.into(),
            imported_at,
            || Ok(bundled.text.into()),
        )?;
        if bundled.provides_io && self.io_constructors.is_none() {
            self.io_constructors = Some(IoConstructors::from_bindings(
                module.bindings()?,
                module.structure.body.span,
            )?);
        }
        Ok(module)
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

        if !self.loading.insert(origin.clone()) {
            return Err(Diagnostic::new(
                imported_at.expect("a cycle closes at an explicit or implicit import"),
                format!("Circular module import of `{name}`"),
            ));
        }

        let result = read().and_then(|text| {
            let source = sources.add(name, origin.clone(), text);
            let unit = parse_module(source)?;

            let bundled = match origin {
                SourceOrigin::Bundled(id) => Some(id.module()),
                _ => None,
            };

            let prelude = bundled.map_or(PreludeScope::Full, |module| module.prelude_scope);
            let (mut env, specs) =
                self.scope_with_prelude(sources, Some(unit.body.span), prelude)?;

            if let Some(install) = bundled.and_then(|module| module.install_intrinsics) {
                install(&mut env);
            }

            let mut scope = self.import_scope(sources, unit.imports, env, specs)?;
            let mut body = fixity::resolve(unit.body, &scope.specs);
            if let Some(prepare) = bundled.and_then(|module| module.prepare_body) {
                prepare(&mut body.value);
            }
            let body = Rc::new(body);
            let exports = exported_bindings(&body);

            scope
                .namespaces
                .retain(|name, _| !exports.contains_key(name));

            Ok(Rc::new(Module {
                structure: Struct {
                    ctor: DefinitionId::Module((body.span.start..body.span.start).into()),
                    name: None,
                    body,
                    args: Rc::default(),
                    applied_env: scope.env,
                    initial_fields: scope.namespaces.keys().copied().collect(),
                },
                exports,
                children: scope.namespaces,
                initialized: OnceCell::new(),
            }))
        });

        self.loading.remove(&origin);
        match result {
            Ok(module) => {
                self.modules.insert(origin, Rc::clone(&module));
                Ok(module)
            }
            Err(error) => Err(match imported_at {
                Some(span) => error.with_related(span, "Imported here"),
                None => error,
            }),
        }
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

    parse::with_imports(expr)
        .parse(tokens.as_slice().map(source.eof(), Spanned::as_parts))
        .into_result()
        .map_err(|errors| errors.into_iter().next().unwrap().into())
}

fn exported_bindings<'src>(mut expr: &Spanned<Expr<'src>>) -> HashMap<&'src str, Option<Fixity>> {
    let mut exports = HashMap::new();
    loop {
        expr = match &expr.value {
            Expr::Let(Let { patt, body, .. }) => {
                patt.value.visit_binders(&mut |binder| {
                    exports.insert(binder.name, binder.fixity);
                });
                body
            }
            Expr::LetRec(LetRec { bindings, body }) => {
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
        for (id, core, arrays, strings, tuples) in [
            (BundledId::Res, true, true, true, true),
            (BundledId::Array, true, false, false, true),
            (BundledId::Str, true, false, false, true),
            (BundledId::Tuple, true, false, false, false),
            (BundledId::Opt, true, false, false, false),
            (BundledId::Io, false, false, false, false),
            (BundledId::Ops, false, false, false, false),
        ] {
            let module = imports.load_bundled(&mut sources, id, None).unwrap();
            let env = &module.structure.applied_env;
            let path = id.module().path;
            assert_eq!(env.get("io").is_some(), core, "{path}: io");
            assert_eq!(env.get("+").is_some(), core, "{path}: +");
            assert_eq!(env.get("array").is_some(), arrays, "{path}: array");
            assert_eq!(env.get("str").is_some(), strings, "{path}: str");
            assert_eq!(env.get("tuple").is_some(), tuples, "{path}: tuple");
        }
    }
}
