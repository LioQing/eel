use super::*;

pub use case::*;
pub use r#fn::*;
pub use r#if::*;
pub use r#let::*;
pub use main::*;
pub use ops::*;
pub use patt::*;

#[derive(Debug, Clone)]
pub struct Import<'src> {
    pub root: Spanned<&'src str>,
    pub tail: Vec<Spanned<&'src str>>,
    pub member: Option<ImportMember<'src>>,
}

impl<'src> Import<'src> {
    pub fn binding(&self) -> Spanned<&'src str> {
        let leaf = self.tail.last().copied().unwrap_or(self.root);
        match &self.member {
            Some(member) => member.alias.unwrap_or(match member.target {
                ImportTarget::Namespace => leaf,
                ImportTarget::Symbol(name) => name,
            }),
            None => leaf,
        }
    }
}

#[derive(Debug, Clone)]
pub struct ImportMember<'src> {
    pub target: ImportTarget<'src>,
    pub alias: Option<Spanned<&'src str>>,
}

#[derive(Debug, Clone, Copy)]
pub enum ImportTarget<'src> {
    Namespace,
    Symbol(Spanned<&'src str>),
}

pub struct WithImports<'src, T> {
    pub imports: Vec<Spanned<Import<'src>>>,
    pub body: T,
}

mod patt {
    use super::*;

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub struct Binder<'src> {
        pub name: &'src str,
        pub fixity: Option<Fixity>,
    }

    impl<'src> From<&'src str> for Binder<'src> {
        fn from(name: &'src str) -> Self {
            Self { name, fixity: None }
        }
    }

    impl fmt::Display for Binder<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            if let Some(Fixity { assoc, precedence }) = self.fixity {
                let keyword = match assoc {
                    OpAssoc::Left => "opl",
                    OpAssoc::Right => "opr",
                };
                write!(f, "{keyword} {precedence} ")?;
            }
            write!(f, "{}", self.name)
        }
    }

    impl SpanlessPartialEq for Binder<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self == other
        }
    }

    #[derive(Debug, Clone, PartialEq, Eq)]
    pub struct PattPath<'src> {
        pub root: &'src str,
        pub fields: Vec<&'src str>,
    }

    impl<'src> From<&'src str> for PattPath<'src> {
        fn from(root: &'src str) -> Self {
            Self {
                root,
                fields: Vec::new(),
            }
        }
    }

    impl fmt::Display for PattPath<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "{}", self.root)?;
            for field in &self.fields {
                write!(f, ".{field}")?;
            }
            Ok(())
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct StructPatt<'src> {
        pub path: Option<PattPath<'src>>,
        pub args: Spanned<Vec<Spanned<Patt<'src>>>>,
        pub members: Option<MemberPatts<'src>>,
    }

    impl SpanlessPartialEq for StructPatt<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.path == other.path
                && self.args.spanless_eq(&other.args)
                && self.members.spanless_eq(&other.members)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct MemberPatts<'src> {
        pub fields: Vec<(&'src str, Spanned<Patt<'src>>)>,
        pub rest: bool,
    }

    impl SpanlessPartialEq for MemberPatts<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.rest == other.rest
                && self.fields.len() == other.fields.len()
                && self
                    .fields
                    .iter()
                    .zip(&other.fields)
                    .all(|((n, p), (m, q))| n == m && p.spanless_eq(q))
        }
    }

    impl fmt::Display for MemberPatts<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, " {{")?;
            for (i, (name, patt)) in self.fields.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{name}")?;
                if !matches!(patt.value, Patt::Var(b) if b.name == *name && b.fixity.is_none()) {
                    write!(f, " = {}", patt.value)?;
                }
            }
            if self.rest {
                if !self.fields.is_empty() {
                    write!(f, ", ")?;
                }
                write!(f, "..")?;
            }
            write!(f, "}}")
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct AliasPatt<'src> {
        pub binder: Spanned<Binder<'src>>,
        pub patt: Box<Spanned<Patt<'src>>>,
    }

    impl SpanlessPartialEq for AliasPatt<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.binder.spanless_eq(&other.binder) && self.patt.spanless_eq(&other.patt)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub enum TemplateTag<'src> {
        Named(PattPath<'src>),
        Inline(Rc<Template<'src, Expr<'src>>>),
    }

    impl fmt::Display for TemplateTag<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Named(path) => write!(f, "#{path}"),
                Self::Inline(template) => write!(f, "{template}"),
            }
        }
    }

    impl SpanlessPartialEq for TemplateTag<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            match (self, other) {
                (Self::Named(l), Self::Named(r)) => l == r,
                (Self::Inline(l), Self::Inline(r)) => l.spanless_eq(r),
                _ => false,
            }
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq)]
    pub enum MemberTarget {
        Module,
        Any,
    }

    #[derive(Debug, Clone, PartialEq)]
    pub enum Patt<'src> {
        ModName(PattPath<'src>),
        Members(MemberTarget, MemberPatts<'src>),
        Var(Binder<'src>),
        Wildcard,
        Rest,
        TemplateTag(TemplateTag<'src>),
        FnName(PattPath<'src>),
        FnSignature(Params<'src>, Option<MemberPatts<'src>>),
        Lit(Value<'src>),
        Str(Rc<String>),
        Tuple(Vec<Spanned<Self>>),
        Array(Vec<Spanned<Self>>),
        Struct(StructPatt<'src>),
        Or(Vec<Spanned<Self>>),
        Union(Vec<Spanned<Self>>),
        Alias(AliasPatt<'src>),
    }

    impl<'src> Patt<'src> {
        pub fn is_rest(&self) -> bool {
            match self {
                Self::Rest => true,
                Self::Alias(alias) => matches!(alias.patt.value, Self::Rest),
                _ => false,
            }
        }

        fn ends_with_explicit_template(&self) -> bool {
            match self {
                Self::TemplateTag(TemplateTag::Inline(template)) => !template.is_shorthand(),
                Self::Or(branches) | Self::Union(branches) => branches.last().is_some_and(|last| {
                    // Nested alternatives are printed in parentheses.
                    !matches!(last.value, Self::Or(_)) && last.value.ends_with_explicit_template()
                }),
                _ => false,
            }
        }

        /// A union branch must test a single named outer constructor.
        pub fn union_path(&self) -> Option<&PattPath<'src>> {
            match self {
                Self::Struct(s) => s.path.as_ref(),
                Self::Alias(a) => a.patt.value.union_path(),
                _ => None,
            }
        }

        /// Visits bindings in pattern order, using the first branch of each alternative.
        pub fn visit_binders(&self, visit: &mut impl FnMut(Binder<'src>)) {
            let children = match self {
                Self::Var(binder) => {
                    visit(*binder);
                    return;
                }
                Self::Alias(AliasPatt { binder, patt }) => {
                    visit(binder.value);
                    patt.value.visit_binders(visit);
                    return;
                }
                Self::Or(alternatives) | Self::Union(alternatives) => {
                    if let Some(first) = alternatives.first() {
                        first.value.visit_binders(visit);
                    }
                    return;
                }
                Self::Tuple(elements) | Self::Array(elements) => elements.as_slice(),
                Self::Members(_, members) | Self::FnSignature(_, Some(members)) => {
                    for (_, patt) in &members.fields {
                        patt.value.visit_binders(visit);
                    }
                    return;
                }
                Self::Struct(StructPatt { args, members, .. }) => {
                    for arg in &args.value {
                        arg.value.visit_binders(visit);
                    }
                    if let Some(members) = members {
                        for (_, patt) in &members.fields {
                            patt.value.visit_binders(visit);
                        }
                    }
                    return;
                }
                Self::Wildcard
                | Self::Lit(_)
                | Self::Str(_)
                | Self::Rest
                | Self::TemplateTag(_)
                | Self::FnName(_)
                | Self::ModName(_)
                | Self::FnSignature(_, None) => return,
            };
            for child in children {
                child.value.visit_binders(visit);
            }
        }
    }

    impl<'src> From<&'src str> for Spanned<Patt<'src>> {
        fn from(name: &'src str) -> Self {
            Spanned::new(Patt::Var(name.into()), 0..0)
        }
    }

    impl<'src> fmt::Display for Patt<'src> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            fn fmt_fields(
                f: &mut fmt::Formatter<'_>,
                args: &Params<'_>,
                members: &Option<MemberPatts<'_>>,
            ) -> fmt::Result {
                write!(
                    f,
                    "({})",
                    args.value
                        .iter()
                        .map(|p| p.value.to_string())
                        .collect::<Vec<_>>()
                        .join(", "),
                )?;
                if let Some(members) = members {
                    write!(f, "{members}")?;
                }
                Ok(())
            }

            match self {
                Patt::Var(ident) => write!(f, "{ident}"),
                Patt::Wildcard => write!(f, "_"),
                Patt::Rest => write!(f, ".."),
                Patt::TemplateTag(tag) => write!(f, "{tag}"),
                Patt::FnName(name) => write!(f, "fn {name}"),
                Patt::ModName(name) => write!(f, "mod {name}"),
                Patt::Members(MemberTarget::Module, members) => write!(f, "mod{members}"),
                Patt::Members(MemberTarget::Any, members) => write!(f, "_{members}"),
                Patt::Lit(value) => write!(f, "{value}"),
                Patt::Str(text) => write!(f, "{text:?}"),
                Patt::Tuple(elements) => fmt_tuple(f, elements.iter().map(|e| &e.value)),
                Patt::Array(elements) => fmt_array(f, elements.iter().map(|e| &e.value)),
                Patt::FnSignature(args, members) => {
                    write!(f, "fn")?;
                    fmt_fields(f, args, members)
                }
                Patt::Struct(StructPatt {
                    path,
                    args,
                    members,
                }) => {
                    if let Some(path) = path {
                        write!(f, "{path}")?;
                    } else {
                        write!(f, "_")?;
                    }
                    fmt_fields(f, args, members)
                }
                Patt::Or(alternatives) | Patt::Union(alternatives) => {
                    let separator = if matches!(self, Patt::Or(_)) {
                        " | "
                    } else {
                        " + "
                    };
                    for (index, patt) in alternatives.iter().enumerate() {
                        if index > 0 {
                            write!(f, "{separator}")?;
                        }
                        match &patt.value {
                            inner @ (Patt::Or(_) | Patt::Alias(_)) => write!(f, "({inner})")?,
                            // An explicit template body would consume the next alternative.
                            inner
                                if index + 1 < alternatives.len()
                                    && inner.ends_with_explicit_template() =>
                            {
                                write!(f, "({inner})")?
                            }
                            inner => write!(f, "{inner}")?,
                        }
                    }
                    Ok(())
                }
                Patt::Alias(AliasPatt { binder, patt })
                    if binder.value.name == IMPLICIT_TEMPLATE_HOLE =>
                {
                    write!(f, "{}", patt.value)
                }
                Patt::Alias(AliasPatt { binder, patt }) => match &patt.value {
                    inner if inner.ends_with_explicit_template() => {
                        write!(f, "({inner}) as {}", binder.value)
                    }
                    inner => write!(f, "{inner} as {}", binder.value),
                },
            }
        }
    }

    impl<'src> SpanlessPartialEq for Patt<'src> {
        fn spanless_eq(&self, other: &Self) -> bool {
            match (self, other) {
                (Patt::Var(l), Patt::Var(r)) => l == r,
                (Patt::Wildcard, Patt::Wildcard) => true,
                (Patt::Rest, Patt::Rest) => true,
                (Patt::TemplateTag(l), Patt::TemplateTag(r)) => l.spanless_eq(r),
                (Patt::FnName(l), Patt::FnName(r)) => l == r,
                (Patt::ModName(l), Patt::ModName(r)) => l == r,
                (Patt::Members(a, l), Patt::Members(b, r)) => a == b && l.spanless_eq(r),
                (Patt::FnSignature(l, a), Patt::FnSignature(r, b)) => {
                    l.spanless_eq(r) && a.spanless_eq(b)
                }
                (Patt::Lit(l), Patt::Lit(r)) => l.spanless_eq(r),
                (Patt::Str(l), Patt::Str(r)) => l == r,
                (Patt::Tuple(l), Patt::Tuple(r)) | (Patt::Array(l), Patt::Array(r)) => {
                    l.spanless_eq(r)
                }
                (Patt::Struct(l), Patt::Struct(r)) => l.spanless_eq(r),
                (Patt::Or(l), Patt::Or(r)) | (Patt::Union(l), Patt::Union(r)) => l.spanless_eq(r),
                (Patt::Alias(l), Patt::Alias(r)) => l.spanless_eq(r),
                _ => false,
            }
        }
    }
}

mod r#fn {
    use super::*;

    pub type Params<'src> = Spanned<Vec<Spanned<Patt<'src>>>>;

    // `#` cannot occur in a source identifier, so the implicit hole cannot capture a name.
    pub const IMPLICIT_TEMPLATE_HOLE: &str = "#hole";

    /// A reusable pattern whose named holes are exposed in parameter order.
    #[derive(Debug, Clone, PartialEq)]
    pub struct Template<'src, E> {
        pub pattern: Spanned<Patt<'src>>,
        pub params: Vec<&'src str>,
        pub constructible: bool,
        pub guard: Option<Box<Spanned<E>>>,
    }

    impl<E> Template<'_, E> {
        pub fn is_shorthand(&self) -> bool {
            matches!(self.params.as_slice(), [IMPLICIT_TEMPLATE_HOLE])
        }
    }

    impl<E: fmt::Display> fmt::Display for Template<'_, E> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            if self.is_shorthand()
                && let Patt::Alias(alias) = &self.pattern.value
            {
                write!(f, "#{{{}}}", alias.patt.value)?;
            } else {
                write!(f, "#({}) {}", self.params.join(", "), self.pattern.value)?;
            }
            if let Some(guard) = &self.guard {
                write!(f, " if {{ {} }}", guard.value)?;
            }
            Ok(())
        }
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for Template<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.pattern.spanless_eq(&other.pattern)
                && self.params == other.params
                && self.guard.spanless_eq(&other.guard)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct Call<E> {
        pub origin: CallOrigin,
        pub callee: Box<Spanned<E>>,
        pub args: Spanned<Vec<Spanned<E>>>,
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub enum CallOrigin {
        Ordinary,
        Infix,
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for Call<E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.origin == other.origin
                && self.callee.spanless_eq(&other.callee)
                && self.args.spanless_eq(&other.args)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct Eval<'src, E> {
        pub operand: Box<Spanned<E>>,
        pub field: Option<Spanned<&'src str>>,
    }

    impl<'src, E> Eval<'src, E> {
        pub fn new(operand: Spanned<E>, field: Option<Spanned<&'src str>>) -> Self {
            Self {
                operand: Box::new(operand),
                field,
            }
        }
    }

    impl<E: fmt::Display> fmt::Display for Eval<'_, E> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(
                f,
                "{}.{}",
                self.operand.value,
                self.field.map_or("", |field| field.value)
            )
        }
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for Eval<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.operand.spanless_eq(&other.operand) && self.field.spanless_eq(&other.field)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct FnExpr<'src, Body> {
        pub self_name: Option<&'src str>,
        pub params: Params<'src>,
        pub body: Body,
    }

    impl<Body: SpanlessPartialEq> SpanlessPartialEq for FnExpr<'_, Body> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.self_name == other.self_name
                && self.params.spanless_eq(&other.params)
                && self.body.spanless_eq(&other.body)
        }
    }
}

mod r#if {
    use super::*;

    #[derive(Debug, Clone, PartialEq)]
    pub struct If<E> {
        pub condition: Box<Spanned<E>>,
        pub then_branch: Box<Spanned<E>>,
        pub else_branch: Box<Spanned<E>>,
    }

    impl<E: fmt::Display> fmt::Display for If<E> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(
                f,
                "if {} {{ {} }} else {{ {} }}",
                self.condition.value, self.then_branch.value, self.else_branch.value
            )
        }
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for If<E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.condition.spanless_eq(&other.condition)
                && self.then_branch.spanless_eq(&other.then_branch)
                && self.else_branch.spanless_eq(&other.else_branch)
        }
    }
}

mod case {
    use super::*;

    #[derive(Debug, Clone, PartialEq)]
    pub struct CaseArm<'src, E> {
        pub patt: Spanned<Patt<'src>>,
        pub guard: Option<Box<Spanned<E>>>,
        pub body: Box<Spanned<E>>,
    }

    impl<E: fmt::Display> fmt::Display for CaseArm<'_, E> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "{}", self.patt.value)?;
            if let Some(guard) = &self.guard {
                write!(f, " if {}", guard.value)?;
            }
            write!(f, " => {}", self.body.value)
        }
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for CaseArm<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.patt.spanless_eq(&other.patt)
                && self.guard.spanless_eq(&other.guard)
                && self.body.spanless_eq(&other.body)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct Case<'src, E> {
        pub scrutinee: Box<Spanned<E>>,
        pub arms: Spanned<Vec<CaseArm<'src, E>>>,
    }

    impl<E: fmt::Display> fmt::Display for Case<'_, E> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            write!(f, "case {} {{ ", self.scrutinee.value)?;
            for (i, arm) in self.arms.value.iter().enumerate() {
                if i > 0 {
                    write!(f, ", ")?;
                }
                write!(f, "{arm}")?;
            }
            write!(f, " }}")
        }
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for Case<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.scrutinee.spanless_eq(&other.scrutinee) && self.arms.spanless_eq(&other.arms)
        }
    }
}

mod ops {
    use super::*;

    #[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
    pub enum OpAssoc {
        #[default]
        Left,
        Right,
    }

    #[derive(Debug, Default, Clone, Copy, PartialEq, Eq)]
    pub struct Fixity {
        pub assoc: OpAssoc,
        pub precedence: i64,
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    pub struct OpSpec<'src> {
        pub name: &'src str,
        pub fixity: Fixity,
    }

    impl<'src> From<Binder<'src>> for OpSpec<'src> {
        fn from(binder: Binder<'src>) -> Self {
            Self {
                name: binder.name,
                fixity: binder.fixity.unwrap_or_default(),
            }
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct OpStep<'src> {
        pub op: Spanned<SyntaxExpr<'src>>,
        pub rhs: Spanned<SyntaxExpr<'src>>,
    }

    impl SpanlessPartialEq for OpStep<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.op.spanless_eq(&other.op) && self.rhs.spanless_eq(&other.rhs)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct Ops<'src> {
        pub first: Box<Spanned<SyntaxExpr<'src>>>,
        pub rest: Vec<OpStep<'src>>,
    }

    impl SpanlessPartialEq for Ops<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.first.spanless_eq(&other.first) && self.rest.spanless_eq(&other.rest)
        }
    }
}

mod r#let {
    use super::*;

    #[derive(Debug, Clone, PartialEq)]
    pub struct RecBinding<'src, E> {
        pub binder: Spanned<Binder<'src>>,
        // The grammar restricts this to function and template literals.
        pub init: Spanned<E>,
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for RecBinding<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.binder.spanless_eq(&other.binder) && self.init.spanless_eq(&other.init)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct LetItem<'src> {
        pub patt: Spanned<Patt<'src>>,
        pub init: Spanned<SyntaxExpr<'src>>,
    }

    impl SpanlessPartialEq for LetItem<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.patt.spanless_eq(&other.patt) && self.init.spanless_eq(&other.init)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct LetRec<'src, E> {
        pub bindings: Vec<RecBinding<'src, E>>,
        pub body: Box<Spanned<E>>,
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for LetRec<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.bindings.spanless_eq(&other.bindings) && self.body.spanless_eq(&other.body)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct LetBind<'src> {
        pub patt: Box<Spanned<Patt<'src>>>,
        pub arrow: Span,
        pub action: Box<Spanned<SyntaxExpr<'src>>>,
        pub body: Box<Spanned<SyntaxExpr<'src>>>,
    }

    impl SpanlessPartialEq for LetBind<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.patt.spanless_eq(&other.patt)
                && self.action.spanless_eq(&other.action)
                && self.body.spanless_eq(&other.body)
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub struct Let<'src, E> {
        pub patt: Box<Spanned<Patt<'src>>>,
        pub init: Box<Spanned<E>>,
        pub body: Box<Spanned<E>>,
    }

    impl<E: SpanlessPartialEq> SpanlessPartialEq for Let<'_, E> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.patt.spanless_eq(&other.patt)
                && self.init.spanless_eq(&other.init)
                && self.body.spanless_eq(&other.body)
        }
    }
}

mod main {
    use super::*;

    #[derive(Debug)]
    pub enum ReplItem<'src> {
        Expr(Spanned<SyntaxExpr<'src>>),
        Let(LetItem<'src>),
        LetRec(Vec<RecBinding<'src, SyntaxExpr<'src>>>),
    }

    impl fmt::Display for ReplItem<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Self::Expr(expr) => write!(f, "{}", expr.value),
                Self::Let(LetItem { patt, init }) => {
                    write!(f, "let {} = {}", patt.value, init.value)
                }
                Self::LetRec(bindings) => fmt_let_rec(f, bindings),
            }
        }
    }

    impl SpanlessPartialEq for ReplItem<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            match (self, other) {
                (Self::Expr(l), Self::Expr(r)) => l.spanless_eq(r),
                (Self::Let(l), Self::Let(r)) => l.spanless_eq(r),
                (Self::LetRec(l), Self::LetRec(r)) => l.spanless_eq(r),
                _ => false,
            }
        }
    }

    #[derive(Debug, Clone, PartialEq)]
    pub enum SyntaxExpr<'src> {
        Atom(Expr<'src>),
        Template(Box<Template<'src, Self>>),
        Block(Box<Spanned<Self>>),
        Group(Box<Spanned<Self>>),
        Tuple(Vec<Spanned<Self>>),
        Array(Vec<Spanned<Self>>),
        Call(Call<Self>),
        Eval(Eval<'src, Self>),
        Mod(Box<Spanned<Self>>),
        Fn(FnExpr<'src, Box<Spanned<Self>>>),
        If(If<Self>),
        Case(Case<'src, Self>),
        Ops(Ops<'src>),
        LetBind(LetBind<'src>),
        Let(Let<'src, Self>),
        LetRec(LetRec<'src, Self>),
    }

    impl<'src> SyntaxExpr<'src> {
        pub fn pairs_with(&self, other: &Self) -> bool {
            matches!(
                (self, other),
                (Self::Fn(_), Self::Mod(_)) | (Self::Mod(_), Self::Fn(_))
            )
        }

        pub fn module_tail(mut expr: &Spanned<Self>) -> &Spanned<Self> {
            loop {
                expr = match &expr.value {
                    Self::Let(binding) => &binding.body,
                    Self::LetRec(group) => &group.body,
                    _ => return expr,
                };
            }
        }
    }

    impl<'src> fmt::Display for SyntaxExpr<'src> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                SyntaxExpr::Atom(expr) => write!(f, "{expr}"),
                SyntaxExpr::Template(template) => write!(f, "{template}"),
                SyntaxExpr::Block(expr) => write!(f, "{{ {} }}", expr.value),
                SyntaxExpr::Group(expr) => write!(f, "({})", expr.value),
                SyntaxExpr::Tuple(elements) => fmt_tuple(f, elements.iter().map(|e| &e.value)),
                SyntaxExpr::Array(elements) => fmt_array(f, elements.iter().map(|e| &e.value)),
                SyntaxExpr::Call(Call { callee, args, .. }) => write!(
                    f,
                    "{}({})",
                    callee.value,
                    args.value
                        .iter()
                        .map(|e| e.value.to_string())
                        .collect::<Vec<_>>()
                        .join(", "),
                ),
                SyntaxExpr::Eval(expr) => write!(f, "{expr}"),
                SyntaxExpr::Mod(body) => write!(f, "mod {{ {} }}", body.value),
                SyntaxExpr::Fn(FnExpr {
                    params,
                    body,
                    self_name,
                }) => {
                    fmt_fn_head(f, params, *self_name)?;
                    write!(f, " {{{}}}", body.value)
                }
                SyntaxExpr::If(expr) => write!(f, "{expr}"),
                SyntaxExpr::Case(expr) => write!(f, "{expr}"),
                SyntaxExpr::Ops(Ops { first, rest }) => {
                    let mut result = first.value.to_string();
                    for OpStep { op, rhs } in rest {
                        result.push_str(&format!(" {} {}", op.value, rhs.value));
                    }
                    write!(f, "({result})")
                }
                SyntaxExpr::LetBind(b) => write!(
                    f,
                    "let {} <- {}; {}",
                    b.patt.value, b.action.value, b.body.value
                ),
                SyntaxExpr::Let(Let { patt, init, body }) => {
                    write!(f, "let {} = {}; {}", patt.value, init.value, body.value)
                }
                SyntaxExpr::LetRec(LetRec { bindings, body }) => {
                    fmt_let_rec(f, bindings)?;
                    write!(f, " {}", body.value)
                }
            }
        }
    }

    impl SpanlessPartialEq for SyntaxExpr<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            match (self, other) {
                (SyntaxExpr::Atom(l), SyntaxExpr::Atom(r)) => l.spanless_eq(r),
                (SyntaxExpr::Template(l), SyntaxExpr::Template(r)) => l.spanless_eq(r),
                (SyntaxExpr::Block(l), SyntaxExpr::Block(r)) => l.spanless_eq(r),
                (SyntaxExpr::Group(l), SyntaxExpr::Group(r)) => l.spanless_eq(r),
                (SyntaxExpr::Tuple(l), SyntaxExpr::Tuple(r)) => l.spanless_eq(r),
                (SyntaxExpr::Array(l), SyntaxExpr::Array(r)) => l.spanless_eq(r),
                (SyntaxExpr::Call(l), SyntaxExpr::Call(r)) => l.spanless_eq(r),
                (SyntaxExpr::Eval(l), SyntaxExpr::Eval(r)) => l.spanless_eq(r),
                (SyntaxExpr::Mod(l), SyntaxExpr::Mod(r)) => l.value.spanless_eq(&r.value),
                (SyntaxExpr::Fn(l), SyntaxExpr::Fn(r)) => l.spanless_eq(r),
                (SyntaxExpr::If(l), SyntaxExpr::If(r)) => l.spanless_eq(r),
                (SyntaxExpr::Case(l), SyntaxExpr::Case(r)) => l.spanless_eq(r),
                (SyntaxExpr::Ops(l), SyntaxExpr::Ops(r)) => l.spanless_eq(r),
                (SyntaxExpr::LetBind(l), SyntaxExpr::LetBind(r)) => l.spanless_eq(r),
                (SyntaxExpr::Let(l), SyntaxExpr::Let(r)) => l.spanless_eq(r),
                (SyntaxExpr::LetRec(l), SyntaxExpr::LetRec(r)) => l.spanless_eq(r),
                _ => false,
            }
        }
    }
}
