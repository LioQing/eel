pub use std::fmt;
use std::rc::Rc;

use chumsky::span::SimpleSpan;

use super::diagnostic::Diagnostic;

pub use fixity::*;
pub use interp::*;
pub use lex::*;
pub use parse::*;

pub type Span = SimpleSpan;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Spanned<T> {
    pub value: T,
    pub span: Span,
}

impl<T> Spanned<T> {
    pub fn new(value: T, span: impl Into<Span>) -> Self {
        Self {
            value,
            span: span.into(),
        }
    }

    pub fn as_parts(&self) -> (&T, &Span) {
        (&self.value, &self.span)
    }

    pub fn map<U>(self, f: impl FnOnce(T) -> U) -> Spanned<U> {
        Spanned::new(f(self.value), self.span)
    }
}

#[allow(dead_code)] // trait only used by tests
pub trait SpanlessPartialEq {
    fn spanless_eq(&self, other: &Self) -> bool;
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Spanned<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.value.spanless_eq(&other.value)
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Box<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.as_ref().spanless_eq(other.as_ref())
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Rc<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.as_ref().spanless_eq(other.as_ref())
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Vec<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().zip(other.iter()).all(|(l, r)| l.spanless_eq(r))
    }
}

impl<T: SpanlessPartialEq> SpanlessPartialEq for Option<T> {
    fn spanless_eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Some(l), Some(r)) => l.spanless_eq(r),
            (None, None) => true,
            _ => false,
        }
    }
}

impl SpanlessPartialEq for &str {
    fn spanless_eq(&self, other: &Self) -> bool {
        self.eq(other)
    }
}

fn fmt_tuple(
    f: &mut fmt::Formatter<'_>,
    elements: impl ExactSizeIterator<Item = impl fmt::Display>,
) -> fmt::Result {
    let singleton = elements.len() == 1;
    write!(f, "(")?;
    for (index, element) in elements.enumerate() {
        if index > 0 {
            write!(f, ", ")?;
        }
        write!(f, "{element}")?;
    }
    if singleton {
        write!(f, ",")?;
    }
    write!(f, ")")
}

fn fmt_let_rec<'src>(
    f: &mut fmt::Formatter<'_>,
    bindings: &[RecBinding<'src, SyntaxExpr<'src>>],
) -> fmt::Result {
    write!(f, "let {{")?;
    for binding in bindings {
        write!(f, " {} = ", binding.binder.value)?;
        match &binding.init.value {
            SyntaxExpr::Fn(FnExpr { params, body }) => {
                fmt_fn_head(f, params)?;
                write!(f, " {{ {} }}", body.value)?;
            }
            init => write!(f, "{init}")?,
        }
    }
    write!(f, " }}")
}

fn fmt_fn_head(f: &mut fmt::Formatter<'_>, params: &Params<'_>) -> fmt::Result {
    write!(f, "fn(")?;
    for (index, param) in params.value.iter().enumerate() {
        if index > 0 {
            write!(f, ", ")?;
        }
        write!(f, "{}", param.value)?;
    }
    write!(f, ")")
}

mod lex {
    use super::*;

    #[derive(Debug, Clone, PartialEq)]
    pub enum Token<'src> {
        Unit,
        Float(f64),
        Int(i64),
        Uint(u64),
        Char(char),
        Str(Rc<String>),
        Bool(bool),
        OpenParen,
        CloseParen,
        OpenBrace,
        CloseBrace,
        Comma,
        Dot,
        At,
        Wildcard,
        Fn,
        Import,
        Let,
        If,
        Else,
        Case,
        Opl,
        Opr,
        BindArrow,
        Assign,
        Ident(&'src str),
    }

    impl fmt::Display for Token<'_> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Token::Unit => write!(f, "unit"),
                Token::Float(value) => write!(f, "{value}"),
                Token::Int(value) => write!(f, "{value}"),
                Token::Uint(value) => write!(f, "{}", Prim::Uint(*value)),
                Token::Char(value) => write!(f, "{}", Prim::Char(*value)),
                Token::Str(value) => write!(f, "{value:?}"),
                Token::Bool(value) => write!(f, "{}", Prim::Bool(*value)),
                Token::OpenParen => write!(f, "("),
                Token::CloseParen => write!(f, ")"),
                Token::OpenBrace => write!(f, "{{"),
                Token::CloseBrace => write!(f, "}}"),
                Token::Comma => write!(f, ","),
                Token::Dot => write!(f, "."),
                Token::At => write!(f, "@"),
                Token::Wildcard => write!(f, "_"),
                Token::Fn => write!(f, "fn"),
                Token::Import => write!(f, "import"),
                Token::Let => write!(f, "let"),
                Token::If => write!(f, "if"),
                Token::Else => write!(f, "else"),
                Token::Case => write!(f, "case"),
                Token::Opl => write!(f, "opl"),
                Token::Opr => write!(f, "opr"),
                Token::BindArrow => write!(f, "<-"),
                Token::Assign => write!(f, "="),
                Token::Ident(ident) => write!(f, "{ident}"),
            }
        }
    }

    impl SpanlessPartialEq for Token<'_> {
        fn spanless_eq(&self, other: &Self) -> bool {
            self.eq(other)
        }
    }
}

mod parse {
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
        pub symbols: Option<Vec<Spanned<&'src str>>>,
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
                    if !matches!(patt.value, Patt::Var(b) if b.name == *name && b.fixity.is_none())
                    {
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
        pub enum Patt<'src> {
            Var(Binder<'src>),
            Wildcard,
            Rest,
            TemplateTag(PattPath<'src>),
            FnName(PattPath<'src>),
            FnSignature(Vec<Spanned<Self>>),
            Lit(Value<'src>),
            Str(Rc<String>),
            Tuple(Vec<Spanned<Self>>),
            Struct(StructPatt<'src>),
            Or(Vec<Spanned<Self>>),
            Alias(AliasPatt<'src>),
        }

        impl<'src> Patt<'src> {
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
                    Self::Or(alternatives) => {
                        if let Some(first) = alternatives.first() {
                            first.value.visit_binders(visit);
                        }
                        return;
                    }
                    Self::Tuple(elements) => elements.as_slice(),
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
                    | Self::FnSignature(_) => return,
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
                match self {
                    Patt::Var(ident) => write!(f, "{ident}"),
                    Patt::Wildcard => write!(f, "_"),
                    Patt::Rest => write!(f, ".."),
                    Patt::TemplateTag(path) => write!(f, "@{path}"),
                    Patt::FnName(name) => write!(f, "fn {name}"),
                    Patt::FnSignature(params) => {
                        write!(
                            f,
                            "fn({})",
                            params
                                .iter()
                                .map(|p| p.value.to_string())
                                .collect::<Vec<_>>()
                                .join(", ")
                        )
                    }
                    Patt::Lit(value) => write!(f, "{value}"),
                    Patt::Str(text) => write!(f, "{text:?}"),
                    Patt::Tuple(elements) => fmt_tuple(f, elements.iter().map(|e| &e.value)),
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
                    Patt::Or(alternatives) => {
                        for (index, patt) in alternatives.iter().enumerate() {
                            if index > 0 {
                                write!(f, " | ")?;
                            }
                            match &patt.value {
                                inner @ Patt::Or(_) => write!(f, "({inner})")?,
                                inner => write!(f, "{inner}")?,
                            }
                        }
                        Ok(())
                    }
                    Patt::Alias(AliasPatt { binder, patt }) => match &patt.value {
                        inner @ Patt::Or(_) => write!(f, "{} @ ({inner})", binder.value),
                        inner => write!(f, "{} @ {inner}", binder.value),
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
                    (Patt::TemplateTag(l), Patt::TemplateTag(r)) => l == r,
                    (Patt::FnName(l), Patt::FnName(r)) => l == r,
                    (Patt::FnSignature(l), Patt::FnSignature(r)) => l.spanless_eq(r),
                    (Patt::Lit(l), Patt::Lit(r)) => l.spanless_eq(r),
                    (Patt::Str(l), Patt::Str(r)) => l == r,
                    (Patt::Tuple(l), Patt::Tuple(r)) => l.spanless_eq(r),
                    (Patt::Struct(l), Patt::Struct(r)) => l.spanless_eq(r),
                    (Patt::Or(l), Patt::Or(r)) => l.spanless_eq(r),
                    (Patt::Alias(l), Patt::Alias(r)) => l.spanless_eq(r),
                    _ => false,
                }
            }
        }
    }

    /// [`SyntaxExpr::Call`], [`SyntaxExpr::Eval`], [`SyntaxExpr::Fn`]
    mod r#fn {
        use super::*;

        pub type Params<'src> = Spanned<Vec<Spanned<Patt<'src>>>>;

        /// A reusable pattern whose named holes are exposed in parameter order.
        #[derive(Debug, Clone, PartialEq)]
        pub struct Template<'src, E> {
            pub pattern: Spanned<Patt<'src>>,
            pub params: Vec<&'src str>,
            pub constructible: bool,
            pub guard: Option<Box<Spanned<E>>>,
        }

        impl<E: fmt::Display> fmt::Display for Template<'_, E> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                write!(f, "@({}) {}", self.params.join(", "), self.pattern.value)?;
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
            pub params: Params<'src>,
            pub body: Body,
        }

        impl<Body: SpanlessPartialEq> SpanlessPartialEq for FnExpr<'_, Body> {
            fn spanless_eq(&self, other: &Self) -> bool {
                self.params.spanless_eq(&other.params) && self.body.spanless_eq(&other.body)
            }
        }
    }

    /// [`SyntaxExpr::If`]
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

    /// [`SyntaxExpr::Case`]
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

    /// [`SyntaxExpr::Ops`]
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

    /// [`ReplItem::Let`], [`ReplItem::LetRec`], [`SyntaxExpr::LetBind`], [`SyntaxExpr::Let`], [`SyntaxExpr::LetRec`]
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
            Call(Call<Self>),
            Eval(Eval<'src, Self>),
            Fn(FnExpr<'src, Box<Spanned<Self>>>),
            If(If<Self>),
            Case(Case<'src, Self>),
            Ops(Ops<'src>),
            LetBind(LetBind<'src>),
            Let(Let<'src, Self>),
            LetRec(LetRec<'src, Self>),
        }

        impl<'src> fmt::Display for SyntaxExpr<'src> {
            fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
                match self {
                    SyntaxExpr::Atom(expr) => write!(f, "{expr}"),
                    SyntaxExpr::Template(template) => write!(f, "{template}"),
                    SyntaxExpr::Block(expr) => write!(f, "{{ {} }}", expr.value),
                    SyntaxExpr::Group(expr) => write!(f, "({})", expr.value),
                    SyntaxExpr::Tuple(elements) => fmt_tuple(f, elements.iter().map(|e| &e.value)),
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
                    SyntaxExpr::Fn(FnExpr { params, body }) => {
                        fmt_fn_head(f, params)?;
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
                        "let {} <- {} {}",
                        b.patt.value, b.action.value, b.body.value
                    ),
                    SyntaxExpr::Let(Let { patt, init, body }) => {
                        write!(f, "let {} = {} {}", patt.value, init.value, body.value)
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
                    (SyntaxExpr::Call(l), SyntaxExpr::Call(r)) => l.spanless_eq(r),
                    (SyntaxExpr::Eval(l), SyntaxExpr::Eval(r)) => l.spanless_eq(r),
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
}

mod fixity {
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
        Primitive(PrimType),
    }

    #[derive(Debug, PartialEq)]
    pub struct ClosureDef<'src> {
        pub id: DefinitionId<'src>,
        pub rec_name: Option<&'src str>,
        pub params: Vec<Spanned<Patt<'src>>>,
        pub body: Rc<Spanned<Expr<'src>>>,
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
        Array(rpds::Vector<Rc<Value<'src>>>),
        Str(Rc<String>),
        Tuple(Rc<[Rc<Value<'src>>]>),
    }

    #[derive(Debug, Clone, PartialEq)]
    pub enum Value<'src> {
        Prim(Prim),
        PrimCtor(PrimType),
        Closure(Closure<'src>),
        Template(TemplateValue<'src>),
        Struct(Struct<'src>),
        Native(NativeValue<'src>),
    }

    impl Value<'_> {
        pub fn arity(&self) -> Option<usize> {
            match self {
                Self::Closure(closure) => Some(closure.definition().params.len()),
                Self::Template(value) => Some(value.template.params.len()),
                _ => None,
            }
        }
    }

    impl<'src> fmt::Display for Value<'src> {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            match self {
                Value::Prim(prim) => write!(f, "{prim}"),
                Value::PrimCtor(ty) => write!(f, "<constructor for {}>", ty.constructor_name()),
                Value::Native(_) => f.write_str("<native value>"),
                Value::Template(value) => write!(f, "{}", value.template),
                Value::Closure(closure) => {
                    let ClosureDef {
                        rec_name,
                        params,
                        body,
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
                    if !matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit))) {
                        write!(f, " {{ {} }}", body.value)?
                    }
                    Ok(())
                }
                Value::Struct(applied) => {
                    if let Some((tag, elements)) = crate::lang::builtin::array::contents(applied) {
                        write!(f, "Array({tag}) [")?;
                        for (index, element) in elements.iter().enumerate() {
                            if index > 0 {
                                f.write_str(", ")?;
                            }
                            write!(f, "{element}")?;
                        }
                        return f.write_str("]");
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
        Call(Call<Self>),
        Eval(Eval<'src, Self>),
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
                Expr::Call(Call { callee, args, .. }) => write!(
                    f,
                    "{}({})",
                    callee.value,
                    args.value
                        .iter()
                        .map(|e| e.value.to_string())
                        .collect::<Vec<_>>()
                        .join(", "),
                ),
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
                Expr::Fn(FnExpr { params, body }) => {
                    fmt_fn_head(f, params)?;
                    if matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit))) {
                        Ok(())
                    } else {
                        write!(f, " {{{}}}", body.value)
                    }
                }
                Expr::If(expr) => write!(f, "{expr}"),
                Expr::Case(expr) => write!(f, "{expr}"),
                Expr::Let(Let { patt, init, body }) => {
                    write!(f, "let {} = {} {}", patt.value, init.value, body.value)
                }
                Expr::LetRec(LetRec { bindings, body }) => {
                    write!(f, "let {{")?;
                    for binding in bindings {
                        write!(f, " {} = ", binding.binder.value)?;
                        match &binding.init.value {
                            Expr::Fn(FnExpr { params, body }) => {
                                fmt_fn_head(f, params)?;
                                if !matches!(body.value, Expr::Lit(Value::Prim(Prim::Unit))) {
                                    write!(f, " {{ {} }}", body.value)?;
                                }
                            }
                            init => write!(f, "{init}")?,
                        }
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
                (Expr::Tuple(l), Expr::Tuple(r)) => l.spanless_eq(r),
                (Expr::Call(l), Expr::Call(r)) => l.spanless_eq(r),
                (Expr::Eval(l), Expr::Eval(r)) => l.spanless_eq(r),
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
}

mod interp {
    use super::*;

    pub type Env<'src> = rpds::HashTrieMap<&'src str, Rc<Value<'src>>>;

    #[derive(Debug, Clone, PartialEq)]
    pub struct Binding<'src> {
        pub name: &'src str,
        pub value: Rc<Value<'src>>,
    }

    pub type Bindings<'src> = Vec<Binding<'src>>;

    #[derive(Debug, Clone, PartialEq)]
    pub struct StructArg<'src> {
        pub name: Option<&'src str>,
        pub value: Rc<Value<'src>>,
    }

    pub type StructArgs<'src> = Rc<[StructArg<'src>]>;
}
