use std::{
    cell::OnceCell,
    collections::{HashMap, HashSet},
    fs, io,
    path::{Path, PathBuf},
    rc::Rc,
};

use chumsky::prelude::*;

use crate::{
    RunOptions,
    lang::{builtin, declare::*, diagnostic::Diagnostic, fixity, interp, parse},
};

use super::{
    io_action::IoConstructors,
    source::{Source, SourceMap, SourceOrigin},
};

#[derive(Clone, Copy)]
struct BundledModule {
    path: &'static str,
    text: &'static str,
}

const STD_ROOT: BundledModule = BundledModule {
    path: "std/mod.eel",
    text: include_str!("../std/mod.eel"),
};
const STD_IO: BundledModule = BundledModule {
    path: "std/io.eel",
    text: include_str!("../std/io.eel"),
};
const STD_OPS: BundledModule = BundledModule {
    path: "std/ops.eel",
    text: include_str!("../std/ops.eel"),
};
const STD_OPT: BundledModule = BundledModule {
    path: "std/opt.eel",
    text: include_str!("../std/opt.eel"),
};
const STD_RES: BundledModule = BundledModule {
    path: "std/res.eel",
    text: include_str!("../std/res.eel"),
};
const BUNDLED_MODULES: &[BundledModule] = &[STD_ROOT, STD_IO, STD_OPS, STD_OPT, STD_RES];

pub struct Imports<'src> {
    options: RunOptions,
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
    pub fn new(options: RunOptions) -> Self {
        Self {
            options,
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
        let mut env = builtin::env();
        let mut specs = Vec::new();
        if self.options.std_enabled && self.options.prelude_enabled {
            let io = self.load_bundled(sources, STD_IO, prelude_at)?;
            env.insert_mut("io", io.value());

            let ops = self.load_bundled(sources, STD_OPS, prelude_at)?;
            let bindings = ops.bindings()?;
            for (&name, &fixity) in &ops.exports {
                env.insert_mut(name, Rc::clone(&bindings[name]));
                specs.push(Binder { name, fixity }.into());
            }
        }
        Ok((env, specs))
    }

    pub fn io_constructors(&self) -> Option<IoConstructors<'src>> {
        self.io_constructors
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
        let mut scope = ImportScope {
            env,
            specs,
            namespaces: HashMap::new(),
        };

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

    fn load_bundled(
        &mut self,
        sources: &mut SourceMap<'src>,
        BundledModule { path, text }: BundledModule,
        imported_at: Option<Span>,
    ) -> Result<Rc<Module<'src>>, Diagnostic> {
        let module = self.load_source(
            sources,
            SourceOrigin::Bundled(path),
            path.into(),
            imported_at,
            || Ok(text.into()),
        )?;
        if path == STD_IO.path && self.io_constructors.is_none() {
            self.io_constructors = Some(IoConstructors::from_bindings(
                module.bindings()?,
                module.structure.body.span,
            )?);
        }
        Ok(module)
    }

    fn load(
        &mut self,
        sources: &mut SourceMap<'src>,
        name: &str,
        span: Span,
    ) -> Result<Rc<Module<'src>>, Diagnostic> {
        if name == "std" {
            if !self.options.std_enabled {
                return Err(Diagnostic::new(
                    span,
                    "Cannot load `std`: bundled standard library is disabled (--no-std)",
                ));
            }

            return self.load_bundled(sources, STD_ROOT, Some(span));
        }

        // A bundled module never resolves a child on the local filesystem.
        let directory = match sources.origin(span) {
            SourceOrigin::Bundled(path) => {
                let (directory, _) = path.rsplit_once('/').unwrap();
                let file = format!("{directory}/{name}.eel");
                let index = format!("{directory}/{name}/mod.eel");
                let module = BUNDLED_MODULES
                    .iter()
                    .find(|module| module.path == file || module.path == index)
                    .ok_or_else(|| {
                        Diagnostic::new(
                            span,
                            format!("Unknown bundled module `{directory}/{name}`"),
                        )
                    })?;
                return self.load_bundled(sources, *module, Some(span));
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

            let (env, specs) = match origin {
                SourceOrigin::Bundled(path) if path == STD_IO.path || path == STD_OPS.path => {
                    (builtin::env(), vec![])
                }
                _ => self.initial_scope(sources, Some(unit.body.span))?,
            };

            let mut scope = self.import_scope(sources, unit.imports, env, specs)?;
            let mut body = fixity::resolve(unit.body, &scope.specs);
            if origin == SourceOrigin::Bundled(STD_OPS.path) {
                // Report forwarding failures at the operator use, not inside std.ops.
                builtin::mark_operator_forwarders(&mut body.value);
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
                exports.extend(bindings.iter().map(|member| {
                    let Binder { name, fixity } = member.binder.value;
                    (name, fixity)
                }));
                body
            }
            _ => return exports,
        };
    }
}
