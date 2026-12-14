use super::*;

#[derive(Debug, Clone, PartialEq)]
pub struct Closure<'src> {
    pub name: Option<&'src str>, // Display and struct name
    pub group: Rc<RecursionGroup<'src>>,
    pub closure_index: usize,
}

impl<'src> Closure<'src> {
    pub fn definition(&self) -> &ClosureDef<'src> {
        &self.group.closures[self.closure_index]
    }
}

/// Shared definitions for a recursive `let` group or a standalone closure.
/// Stores definitions, not callable values that would point back to the group.
#[derive(Debug, PartialEq)]
pub struct RecursionGroup<'src> {
    pub modules: std::collections::HashMap<&'src str, ModuleRef<'src>>,
    // Captured before installing the group's recursive bindings.
    pub outer_env: Env<'src>,
    pub closures: Box<[ClosureDef<'src>]>,
    pub templates: Box<[TemplateDef<'src>]>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum DefinitionId<'src> {
    Source(Span),
    Module(Span),
    Builtin(&'src str),
}

#[derive(Debug, PartialEq)]
pub enum ClosureCode<'src> {
    Body(Rc<Spanned<Expr<'src>>>),
    // A nullary native constructor returns an already-built value without an
    // applied environment or a deferred body.
    Constant(ValueRef<'src>),
}

#[derive(Debug, PartialEq)]
pub struct ClosureDef<'src> {
    pub self_name: Option<&'src str>,
    pub id: DefinitionId<'src>,
    pub rec_name: Option<&'src str>,
    pub params: Vec<Spanned<Patt<'src>>>,
    pub code: ClosureCode<'src>,
}

#[derive(Debug, PartialEq)]
pub struct TemplateDef<'src> {
    pub name: &'src str,
    pub template: Rc<Template<'src, Expr<'src>>>,
}

#[derive(Debug, Clone, PartialEq)]
pub enum TemplateScope<'src> {
    Captured(Env<'src>),
    Recursive(Rc<RecursionGroup<'src>>),
}

#[derive(Debug, Clone, PartialEq)]
pub struct TemplateValue<'src> {
    pub template: Rc<Template<'src, Expr<'src>>>,
    pub scope: TemplateScope<'src>,
}

impl TemplateValue<'_> {
    pub fn same_definition(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.template, &other.template)
            && match (&self.scope, &other.scope) {
                (TemplateScope::Captured(a), TemplateScope::Captured(b)) => a.ptr_eq(b),
                (TemplateScope::Recursive(a), TemplateScope::Recursive(b)) => Rc::ptr_eq(a, b),
                _ => false,
            }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub struct Struct<'src> {
    pub self_alias: Option<Rc<SelfAlias<'src>>>,
    pub ctor: DefinitionId<'src>,
    pub name: Option<&'src str>,
    pub body: Rc<Spanned<Expr<'src>>>,
    pub args: StructArgs<'src>,
    pub applied_env: Env<'src>,
    // Parameters for calls, or imported namespaces for modules. Other
    // captured names are not exposed as fields.
    pub initial_fields: Rc<[&'src str]>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum PrimType {
    Unit,
    Float,
    Int,
    Uint,
    Char,
    Bool,
}

impl PrimType {
    pub fn default_value(self) -> Prim {
        match self {
            Self::Unit => Prim::Unit,
            Self::Float => Prim::Float(0.0),
            Self::Int => Prim::Int(0),
            Self::Uint => Prim::Uint(0),
            Self::Char => Prim::Char('\0'),
            Self::Bool => Prim::Bool(false),
        }
    }

    pub fn constructor_name(self) -> &'static str {
        match self {
            Self::Unit => "Unit",
            Self::Float => "Float",
            Self::Int => "Int",
            Self::Uint => "Uint",
            Self::Char => "Char",
            Self::Bool => "Bool",
        }
    }

    pub fn constructor_id(self) -> DefinitionId<'static> {
        DefinitionId::Builtin(match self {
            Self::Unit => "primitive unit constructor",
            Self::Float => "primitive float constructor",
            Self::Int => "primitive int constructor",
            Self::Uint => "primitive uint constructor",
            Self::Char => "primitive char constructor",
            Self::Bool => "primitive bool constructor",
        })
    }
}

impl fmt::Display for PrimType {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(match self {
            Self::Unit => "unit",
            Self::Float => "float",
            Self::Int => "int",
            Self::Uint => "uint",
            Self::Char => "char",
            Self::Bool => "bool",
        })
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Prim {
    Unit,
    Float(f64),
    Int(i64),
    Uint(u64),
    Char(char),
    Bool(bool),
}

impl Prim {
    pub fn prim_type(&self) -> PrimType {
        match self {
            Self::Unit => PrimType::Unit,
            Self::Float(_) => PrimType::Float,
            Self::Int(_) => PrimType::Int,
            Self::Uint(_) => PrimType::Uint,
            Self::Char(_) => PrimType::Char,
            Self::Bool(_) => PrimType::Bool,
        }
    }
}

impl fmt::Display for Prim {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Prim::Unit => write!(f, "unit"),
            Prim::Float(value) => write!(f, "{value}"),
            Prim::Int(value) => write!(f, "{value}"),
            Prim::Uint(value) => write!(f, "{value}u"),
            Prim::Char(value) => match value {
                '\'' => write!(f, r"'\''"),
                '\\' => write!(f, r"'\\'"),
                '\n' => write!(f, r"'\n'"),
                '\r' => write!(f, r"'\r'"),
                '\t' => write!(f, r"'\t'"),
                '\0' => write!(f, r"'\0'"),
                _ => write!(f, "'{value}'"),
            },
            Prim::Bool(value) => write!(f, "{value}"),
        }
    }
}

/// Private storage captured by Rust-backed standard library structs.
#[derive(Debug, Clone, PartialEq)]
pub enum NativeValue<'src> {
    Array(rpds::Vector<ValueRef<'src>>),
    Str(Rc<String>),
    Tuple(Rc<[ValueRef<'src>]>),
}

#[derive(Debug, Clone, PartialEq)]
pub enum Definition<'src> {
    Function(Closure<'src>),
    Module(ModuleRef<'src>),
}

impl<'src> Definition<'src> {
    pub fn members(&self) -> Option<&ModuleRef<'src>> {
        match self {
            Self::Module(module) => Some(module),
            Self::Function(closure) => closure.group.modules.get(closure.definition().rec_name?),
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Value<'src> {
    Prim(Prim),
    Definition(Definition<'src>),
    Template(TemplateValue<'src>),
    Struct(Struct<'src>),
    // Only stored in captured environments, never returned to Eel code.
    Import(ImportedSymbol<'src>),
    Native(NativeValue<'src>),
}

/// Shared ownership of a runtime value, separate from the value's representation.
#[derive(Clone, PartialEq)]
pub struct ValueRef<'src>(Rc<OwnedValue<'src>>);

#[derive(PartialEq)]
struct OwnedValue<'src>(Value<'src>);

impl Drop for OwnedValue<'_> {
    fn drop(&mut self) {
        if matches!(self.0, Value::Prim(_)) {
            return;
        }

        // Only the last Rc owner reaches this point. Drop the value on the
        // checked stack so releasing its children can repeat the check.
        stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            drop(std::mem::replace(&mut self.0, Value::Prim(Prim::Unit)));
        });
    }
}

impl<'src> ValueRef<'src> {
    pub fn new(value: Value<'src>) -> Self {
        Self(Rc::new(OwnedValue(value)))
    }

    #[cfg(test)]
    pub fn ptr_eq(a: &Self, b: &Self) -> bool {
        Rc::ptr_eq(&a.0, &b.0)
    }
}

impl<'src> AsRef<Value<'src>> for ValueRef<'src> {
    fn as_ref(&self) -> &Value<'src> {
        self
    }
}

impl<'src> std::ops::Deref for ValueRef<'src> {
    type Target = Value<'src>;

    fn deref(&self) -> &Self::Target {
        &self.0.as_ref().0
    }
}

impl fmt::Debug for ValueRef<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Debug::fmt(self.as_ref(), f)
    }
}

impl fmt::Display for ValueRef<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(self.as_ref(), f)
    }
}

impl Value<'_> {
    pub fn arity(&self) -> Option<usize> {
        match self {
            Self::Definition(Definition::Function(closure)) => {
                Some(closure.definition().params.len())
            }
            Self::Template(value) => Some(value.template.params.len()),
            _ => None,
        }
    }
}

impl<'src> fmt::Display for Value<'src> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Prim(prim) => write!(f, "{prim}"),
            Value::Native(_) => f.write_str("<native value>"),
            Value::Import(import) => write!(f, "<import {}>", import.name.value),
            Value::Definition(Definition::Module(module)) => {
                let definition = module.definition();
                let body = &definition.structure().body.value;
                f.write_str("()")?;
                if !matches!(body, Expr::Lit(Value::Prim(Prim::Unit))) {
                    write!(f, " {{ {body} }}")?;
                }
                Ok(())
            }
            Value::Template(value) => write!(f, "{}", value.template),
            Value::Definition(Definition::Function(closure)) => {
                let ClosureDef {
                    rec_name,
                    params,
                    code,
                    self_name,
                    ..
                } = closure.definition();
                write!(
                    f,
                    "fn{}{}({})",
                    match rec_name {
                        Some(n) => format!(" {n}"),
                        None => String::new(),
                    },
                    match closure.name {
                        Some(n) if Some(n) != *rec_name => format!("`{n}`"),
                        _ => String::new(),
                    },
                    params
                        .iter()
                        .map(|p| p.value.to_string())
                        .collect::<Vec<_>>()
                        .join(", "),
                )?;
                fmt_self_alias(f, *self_name)?;
                if let ClosureCode::Body(body) = code
                    && !matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit)))
                {
                    write!(f, " {{ {} }}", body.value)?
                }
                Ok(())
            }
            Value::Struct(applied) => {
                if let Some(elements) = crate::lang::builtin::array::contents(applied) {
                    return fmt_array(f, elements.iter());
                }
                if let Some(text) = crate::lang::builtin::str::contents(applied) {
                    return write!(f, "{text:?}");
                }
                if let Some(elements) = crate::lang::builtin::tuple::contents(applied) {
                    return if elements.is_empty() {
                        f.write_str("Tuple()")
                    } else {
                        fmt_tuple(f, elements.iter())
                    };
                }
                let Struct {
                    name, body, args, ..
                } = applied;
                write!(
                    f,
                    "{}({})",
                    name.unwrap_or(""),
                    args.iter()
                        .map(|arg| match arg.name {
                            Some(name) => format!("{name}={}", arg.value),
                            None => arg.value.to_string(),
                        })
                        .collect::<Vec<_>>()
                        .join(", "),
                )?;
                if !matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit))) {
                    write!(f, " {{ {} }}", body.value)?
                }
                Ok(())
            }
        }
    }
}

impl<'src> SpanlessPartialEq for Value<'src> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.eq(other)
    }
}

#[allow(unpredictable_function_pointer_comparisons)] // builtin contains function pointers
#[derive(Debug, Clone, PartialEq)]
pub enum Expr<'src> {
    Err,
    Lit(Value<'src>),
    Str(Rc<String>),
    Var(&'src str),
    Template(Rc<Template<'src, Self>>),
    Tuple(Vec<Spanned<Self>>),
    Array(Vec<Spanned<Self>>),
    Call(Call<Self>),
    Eval(Eval<'src, Self>),
    Mod(Rc<Spanned<Self>>),
    Fn(FnExpr<'src, Rc<Spanned<Self>>>),
    If(If<Self>),
    Case(Case<'src, Self>),
    Let(Let<'src, Self>),
    LetRec(LetRec<'src, Self>),
    Scope(Box<Spanned<Self>>),
    Builtin(fn(&Spanned<Expr<'src>>, &Env<'src>) -> Result<Value<'src>, Diagnostic>),
}

impl<'src> fmt::Display for Expr<'src> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Expr::Err => write!(f, "<error>"),
            Expr::Lit(value) => write!(f, "{value}"),
            Expr::Str(text) => write!(f, "{text:?}"),
            Expr::Var(ident) => write!(f, "{ident}"),
            Expr::Template(template) => write!(f, "{template}"),
            Expr::Tuple(elements) => fmt_tuple(f, elements.iter().map(|e| &e.value)),
            Expr::Array(elements) => fmt_array(f, elements.iter().map(|e| &e.value)),
            Expr::Call(Call { callee, args, .. }) => {
                if let Expr::Template(template) = &callee.value
                    && !template.is_shorthand()
                {
                    write!(f, "({template})")?;
                } else {
                    write!(f, "{}", callee.value)?;
                }
                write!(
                    f,
                    "({})",
                    args.value
                        .iter()
                        .map(|e| e.value.to_string())
                        .collect::<Vec<_>>()
                        .join(", "),
                )
            }
            Expr::Eval(expr) => {
                if expr.field.is_none()
                    && let Expr::Call(Call {
                        origin: CallOrigin::Infix,
                        callee,
                        args,
                    }) = &expr.operand.value
                    && let [lhs, rhs] = args.value.as_slice()
                {
                    write!(f, "({} {} {})", lhs.value, callee.value, rhs.value)
                } else {
                    write!(f, "{expr}")
                }
            }
            Expr::Mod(body) => write!(f, "mod {{ {} }}", body.value),
            Expr::Fn(FnExpr {
                params,
                body,
                self_name,
            }) => {
                fmt_fn_head(f, params, *self_name)?;
                if matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit))) {
                    Ok(())
                } else {
                    write!(f, " {{{}}}", body.value)
                }
            }
            Expr::If(expr) => write!(f, "{expr}"),
            Expr::Case(expr) => write!(f, "{expr}"),
            Expr::Let(Let { patt, init, body }) => {
                write!(f, "let {} = {}; {}", patt.value, init.value, body.value)
            }
            Expr::LetRec(LetRec { bindings, body }) => {
                write!(f, "let {{")?;
                for binding in bindings {
                    write!(f, " {} = ", binding.binder.value)?;
                    match &binding.init.value {
                        Expr::Fn(FnExpr {
                            params,
                            body,
                            self_name,
                        }) => {
                            fmt_fn_head(f, params, *self_name)?;
                            if !matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit))) {
                                write!(f, " {{ {} }}", body.value)?;
                            }
                        }
                        init => write!(f, "{init}")?,
                    }
                    write!(f, ";")?;
                }
                write!(f, " }} {}", body.value)
            }
            Expr::Scope(expr) => write!(f, "{{ {} }}", expr.value),
            Expr::Builtin(_) => write!(f, "<builtin>"),
        }
    }
}

impl<'src> SpanlessPartialEq for Expr<'src> {
    fn spanless_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Expr::Err, Expr::Err) => true,
            (Expr::Lit(l), Expr::Lit(r)) => l.spanless_eq(r),
            (Expr::Str(l), Expr::Str(r)) => l == r,
            (Expr::Var(l), Expr::Var(r)) => l == r,
            (Expr::Template(l), Expr::Template(r)) => l.spanless_eq(r),
            (Expr::Tuple(l), Expr::Tuple(r)) | (Expr::Array(l), Expr::Array(r)) => l.spanless_eq(r),
            (Expr::Call(l), Expr::Call(r)) => l.spanless_eq(r),
            (Expr::Eval(l), Expr::Eval(r)) => l.spanless_eq(r),
            (Expr::Mod(l), Expr::Mod(r)) => l.value.spanless_eq(&r.value),
            (Expr::Fn(l), Expr::Fn(r)) => l.spanless_eq(r),
            (Expr::If(l), Expr::If(r)) => l.spanless_eq(r),
            (Expr::Case(l), Expr::Case(r)) => l.spanless_eq(r),
            (Expr::Let(l), Expr::Let(r)) => l.spanless_eq(r),
            (Expr::LetRec(l), Expr::LetRec(r)) => l.spanless_eq(r),
            (Expr::Scope(l), Expr::Scope(r)) => l.spanless_eq(r),
            _ => false,
        }
    }
}
