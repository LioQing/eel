use chumsky::{input::ValueInput, prelude::*};

use super::{declare::*, diagnostic::Diagnostic};

/// Check delimiter nesting only on failure. A closer may belong to an outer
/// construct, so the parser's list of possible continuations can be misleading.
fn delimiter_error(tokens: &[Spanned<Token<'_>>], eof: Span) -> Option<Diagnostic> {
    let mut stack = Vec::new();
    for token in tokens {
        match token.value {
            Token::OpenParen => stack.push((token, Token::CloseParen)),
            Token::OpenBracket => stack.push((token, Token::CloseBracket)),
            Token::OpenBrace => stack.push((token, Token::CloseBrace)),
            Token::CloseParen | Token::CloseBracket | Token::CloseBrace => {
                let Some((open, expected)) = stack.pop() else {
                    return Some(Diagnostic::new(
                        token.span,
                        format!("Unexpected closing delimiter `{}`", token.value),
                    ));
                };
                if token.value != expected {
                    return Some(
                        Diagnostic::new(
                            token.span,
                            format!("Expected `{expected}`, found `{}`", token.value),
                        )
                        .with_related(open.span, format!("`{}` opened here", open.value)),
                    );
                }
            }
            _ => {}
        }
    }
    let (open, expected) = stack.pop()?;
    Some(
        Diagnostic::new(eof, format!("Expected `{expected}`, found end of input"))
            .with_related(open.span, format!("`{}` opened here", open.value)),
    )
}

pub fn diagnostics(
    tokens: &[Spanned<Token<'_>>],
    eof: Span,
    errors: Vec<Rich<'_, Token<'_>, Span>>,
) -> Vec<Diagnostic> {
    let mut mismatch = delimiter_error(tokens, eof);
    errors
        .into_iter()
        .map(|error| {
            // Preserve earlier syntax errors, except for the end-of-input check
            // after the parser backtracked to a shorter, valid prefix.
            mismatch
                .take_if(|delimiter| {
                    error.span().start >= delimiter.primary_span.start
                        || error
                            .expected()
                            .eq([&chumsky::error::RichPattern::EndOfInput])
                })
                .unwrap_or_else(|| error.into())
        })
        .collect()
}

enum Parenthesized<T> {
    Empty,
    Group(T),
    Tuple(Vec<T>),
}

#[derive(Clone)]
enum Postfix<'src> {
    Call(Spanned<Vec<Spanned<SyntaxExpr<'src>>>>),
    Eval(Option<Spanned<&'src str>>),
}

fn apply_postfix<'src>(
    operand: Spanned<SyntaxExpr<'src>>,
    suffix: Postfix<'src>,
    span: Span,
) -> Spanned<SyntaxExpr<'src>> {
    let expr = match suffix {
        Postfix::Call(args) => SyntaxExpr::Call(Call {
            origin: CallOrigin::Ordinary,
            callee: Box::new(operand),
            args,
        }),
        Postfix::Eval(field) => SyntaxExpr::Eval(Eval::new(operand, field)),
    };
    Spanned::new(expr, span)
}

fn interpolation<'src>(
    callee: Spanned<SyntaxExpr<'src>>,
    fields: Vec<(Spanned<SyntaxExpr<'src>>, Spanned<SyntaxExpr<'src>>)>,
    last: Spanned<SyntaxExpr<'src>>,
    span: Span,
) -> Spanned<SyntaxExpr<'src>> {
    let (mut parts, values): (Vec<_>, Vec<_>) = fields.into_iter().unzip();
    parts.push(last);

    // prefix(parts.iter()., values.iter().).
    let iter = |items| {
        let array = Spanned::new(SyntaxExpr::Array(items), span);
        let method = apply_postfix(array, Postfix::Eval(Some(Spanned::new("iter", span))), span);
        let call = apply_postfix(method, Postfix::Call(Spanned::new(vec![], span)), span);
        apply_postfix(call, Postfix::Eval(None), span)
    };
    let args = Spanned::new(vec![iter(parts), iter(values)], span);
    let call = apply_postfix(callee, Postfix::Call(args), span);
    apply_postfix(call, Postfix::Eval(None), span)
}

fn sorted_binders<'src>(patt: &Patt<'src>) -> Vec<Binder<'src>> {
    let mut binders = Vec::new();
    patt.visit_binders(&mut |binder| binders.push(binder));
    binders.sort_by_key(|binder| binder.name);
    binders
}

fn check_alternative_binders<'src>(
    alternatives: &[Spanned<Patt<'src>>],
    mut emit: impl FnMut(Rich<'src, Token<'src>, Span>),
) {
    let expected = sorted_binders(&alternatives[0].value);
    for alternative in &alternatives[1..] {
        let actual = sorted_binders(&alternative.value);
        if expected
            .iter()
            .map(|b| b.name)
            .ne(actual.iter().map(|b| b.name))
        {
            let message = if expected.len() != actual.len() {
                format!(
                    "Expected {} names to bind to, but got {}",
                    expected.len(),
                    actual.len()
                )
            } else {
                let differences = expected
                    .iter()
                    .zip(actual)
                    .filter(|(expected, actual)| expected.name != actual.name)
                    .map(|(expected, actual)| {
                        format!("expected {}, but got {}", expected.name, actual.name)
                    })
                    .collect::<Vec<_>>()
                    .join("; ");
                format!("Expected matching bind names: {differences}")
            };
            emit(Rich::custom(alternative.span, message));
        } else if expected != actual {
            let describe = |binder: &Binder<'_>| match binder.fixity {
                Some(_) => format!("`{binder}`"),
                None => format!("unannotated `{binder}`"),
            };
            let differences = expected
                .iter()
                .zip(actual)
                .filter(|(expected, actual)| expected.fixity != actual.fixity)
                .map(|(expected, actual)| {
                    format!(
                        "expected {}, but got {}",
                        describe(expected),
                        describe(&actual)
                    )
                })
                .collect::<Vec<_>>()
                .join("; ");
            emit(Rich::custom(
                alternative.span,
                format!("Expected matching bind annotations: {differences}"),
            ));
        }
    }
}

fn parenthesized<'toks, 'src: 'toks, I, T>(
    element: impl Parser<'toks, I, T, extra::Err<Rich<'toks, Token<'src>, Span>>> + Clone,
) -> impl Parser<'toks, I, Parenthesized<T>, extra::Err<Rich<'toks, Token<'src>, Span>>> + Clone
where
    I: ValueInput<'toks, Token = Token<'src>, Span = Span>,
{
    let rest = just(Token::Comma)
        .ignore_then(element.clone())
        .repeated()
        .collect::<Vec<_>>();

    element
        .then(rest)
        .then(just(Token::Comma).or_not())
        .or_not()
        .delimited_by(just(Token::OpenParen), just(Token::CloseParen))
        .map(|contents| match contents {
            None => Parenthesized::Empty,
            Some(((first, rest), None)) if rest.is_empty() => Parenthesized::Group(first),
            Some(((first, rest), _)) => {
                Parenthesized::Tuple(std::iter::once(first).chain(rest).collect())
            }
        })
}

fn bracketed<'toks, 'src: 'toks, I, T>(
    element: impl Parser<'toks, I, T, extra::Err<Rich<'toks, Token<'src>, Span>>> + Clone,
) -> impl Parser<'toks, I, Vec<T>, extra::Err<Rich<'toks, Token<'src>, Span>>> + Clone
where
    I: ValueInput<'toks, Token = Token<'src>, Span = Span>,
{
    element
        .separated_by(just(Token::Comma))
        .allow_trailing()
        .collect()
        .delimited_by(just(Token::OpenBracket), just(Token::CloseBracket))
}

/// Imports are a prefix of a source unit, never part of an expression.
pub fn with_imports<'toks, 'src: 'toks, I, T>(
    body: impl Parser<'toks, I, T, extra::Err<Rich<'toks, Token<'src>, Span>>>,
) -> impl Parser<'toks, I, WithImports<'src, T>, extra::Err<Rich<'toks, Token<'src>, Span>>>
where
    I: ValueInput<'toks, Token = Token<'src>, Span = Span>,
{
    enum GroupMember<'src> {
        Binding(ImportMember<'src>),
        Group {
            head: Spanned<&'src str>,
            tail: Vec<Spanned<&'src str>>,
            members: Vec<GroupMember<'src>>,
        },
    }

    // Keep one import per binding so resolving a submodule does not have to
    // follow paths from unrelated members of the same group.
    fn expand_group<'src>(
        root: Spanned<&'src str>,
        path: &mut Vec<Spanned<&'src str>>,
        members: Vec<GroupMember<'src>>,
        span: Span,
        imports: &mut Vec<Spanned<Import<'src>>>,
    ) {
        for member in members {
            match member {
                GroupMember::Binding(member) => imports.push(Spanned::new(
                    Import {
                        root,
                        tail: path.clone(),
                        member: Some(member),
                    },
                    span,
                )),
                GroupMember::Group {
                    head,
                    tail,
                    members,
                } => {
                    let len = path.len();
                    path.push(head);
                    path.extend(tail);
                    expand_group(root, path, members, span, imports);
                    path.truncate(len);
                }
            }
        }
    }

    let name =
        select! { Token::Ident(name) => name }.map_with(|name, e| Spanned::new(name, e.span()));

    let module = name.try_map(|name, span| {
        if name
            .value
            .contains(['/', '\\', ':', '*', '?', '<', '>', '|', '"'])
            || name.value.chars().any(char::is_control)
        {
            Err(Rich::custom(
                span,
                format!("Invalid module name `{}`", name.value),
            ))
        } else {
            Ok(name)
        }
    });

    let dot = just(Token::Dot).map_with(|_, e| e.span());

    let component = dot
        .clone()
        .then(name)
        .filter(|(dot, name): &(Span, Spanned<_>)| dot.end == name.span.start)
        .map(|(_, name)| name);

    let binding = just(Token::Dot)
        .to(ImportTarget::Namespace)
        .or(name.map(ImportTarget::Symbol))
        .then(just(Token::As).ignore_then(name).or_not())
        .map(|(target, alias)| GroupMember::Binding(ImportMember { target, alias }));

    let tail = component.repeated().collect::<Vec<_>>();
    let group = recursive(|group| {
        let nested = name
            .then(tail.clone())
            .then(group)
            .map(|((head, tail), members)| GroupMember::Group {
                head,
                tail,
                members,
            });
        let members = nested
            .or(binding)
            .separated_by(just(Token::Comma))
            .at_least(1)
            .allow_trailing()
            .collect::<Vec<_>>()
            .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace))
            .map_with(|members, e| Spanned::new(members, e.span()));

        dot.then(members)
            .filter(|(dot, members): &(Span, Spanned<_>)| dot.end == members.span.start)
            .map(|(_, members)| members.value)
    });

    // Once `.{` starts a group, a malformed member list cannot be an
    // ungrouped import followed by a missing whitespace separator.
    let no_group = just(Token::Dot).then(just(Token::OpenBrace)).not();
    let import = just(Token::Import)
        .ignore_then(module)
        .then(tail)
        .then(group.map(Some).or(no_group.map(|_| None)))
        .then(just(Token::Semicolon).or_not())
        .map_with(|(path_and_group, semi), e| {
            (Spanned::new(path_and_group, e.span()), semi.is_some())
        })
        .then(
            any()
                .map_with(|_, e| -> Span { e.span() })
                .rewind()
                .or_not(),
        )
        .validate(|((import, terminated), next), _, emitter| {
            if !terminated
                && let Some(next) = next
                && import.span.end == next.start
            {
                emitter.emit(Rich::custom(
                    next,
                    "Expected whitespace after the import path",
                ));
            }
            import
        })
        .labelled("module import");

    import
        .repeated()
        .collect::<Vec<_>>()
        .then(body)
        .map(|(declarations, body)| {
            let mut imports = Vec::new();
            for declaration in declarations {
                let ((root, mut tail), group) = declaration.value;
                if let Some(members) = group {
                    expand_group(root, &mut tail, members, declaration.span, &mut imports);
                } else {
                    imports.push(Spanned::new(
                        Import {
                            root,
                            tail,
                            member: None,
                        },
                        declaration.span,
                    ));
                }
            }
            WithImports { imports, body }
        })
}

fn template_pattern<'toks, 'src: 'toks, I>(
    patt: impl Parser<'toks, I, Spanned<Patt<'src>>, extra::Err<Rich<'toks, Token<'src>, Span>>> + Clone,
) -> impl Parser<
    'toks,
    I,
    (Vec<Spanned<&'src str>>, Spanned<Patt<'src>>),
    extra::Err<Rich<'toks, Token<'src>, Span>>,
> + Clone
where
    I: ValueInput<'toks, Token = Token<'src>, Span = Span>,
{
    let params = select! { Token::Ident(name) => name }
        .labelled("identifier")
        .map_with(|name, e| Spanned::new(name, e.span()))
        .separated_by(just(Token::Comma))
        .allow_trailing()
        .collect::<Vec<_>>()
        .delimited_by(just(Token::OpenParen), just(Token::CloseParen));
    let checked = patt
        .clone()
        .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace))
        .try_map(|pattern, span: Span| {
            if !sorted_binders(&pattern.value).is_empty() {
                return Err(Rich::custom(
                    pattern.span,
                    "A checked template pattern must not bind names",
                ));
            }

            let param = Spanned::new(IMPLICIT_TEMPLATE_HOLE, span.start..span.start);
            let alias = Patt::Alias(AliasPatt {
                binder: Spanned::new(param.value.into(), param.span),
                patt: Box::new(pattern),
            });
            Ok((vec![param], Spanned::new(alias, span)))
        });
    params.then(patt).or(checked)
}

fn build_template<'toks, 'src: 'toks, E>(
    params: Vec<Spanned<&'src str>>,
    pattern: Spanned<Patt<'src>>,
    guard: Option<Box<Spanned<E>>>,
) -> Result<Template<'src, E>, Rich<'toks, Token<'src>, Span>> {
    let mut unused = std::collections::BTreeSet::new();
    for param in &params {
        if !unused.insert(param.value) {
            return Err(Rich::custom(
                param.span,
                format!("Duplicate template parameter `{}`", param.value),
            ));
        }
    }

    for binder in sorted_binders(&pattern.value) {
        if !unused.remove(binder.name) {
            return Err(Rich::custom(
                pattern.span,
                format!("Undeclared or repeated template hole `{}`", binder.name),
            ));
        }
    }

    if let Some(name) = unused.first() {
        return Err(Rich::custom(
            pattern.span,
            format!("Unused template parameter `{name}`"),
        ));
    }

    Ok(Template {
        constructible: template_constructible(&pattern.value),
        params: params.into_iter().map(|p| p.value).collect(),
        pattern,
        guard,
    })
}

fn template_constructible(patt: &Patt<'_>) -> bool {
    match patt {
        Patt::Var(_) | Patt::FnName(_) | Patt::Lit(_) | Patt::Str(_) => true,
        Patt::Tuple(parts) | Patt::Array(parts) => {
            parts.iter().all(|p| template_constructible(&p.value))
        }
        Patt::Struct(s) => {
            s.path.is_some()
                && s.members.is_none()
                && s.args
                    .value
                    .iter()
                    .all(|p| template_constructible(&p.value))
        }
        // The argument supplies the whole value. Its constraint only has to match.
        Patt::Alias(a) => !patt.is_rest() && sorted_binders(&a.patt.value).is_empty(),
        Patt::Wildcard
        | Patt::ModName(_)
        | Patt::Members(..)
        | Patt::Rest
        | Patt::TemplateTag(_)
        | Patt::FnSignature(..)
        | Patt::Or(_)
        | Patt::Union(_) => false,
    }
}

/// Builds the expression and REPL item parsers from the same grammar.
pub fn expr_and_item_parsers<
    'toks,
    'src: 'toks,
    I: ValueInput<'toks, Token = Token<'src>, Span = Span>,
>() -> (
    impl Parser<'toks, I, Spanned<SyntaxExpr<'src>>, extra::Err<Rich<'toks, Token<'src>, Span>>> + Clone,
    impl Parser<'toks, I, ReplItem<'src>, extra::Err<Rich<'toks, Token<'src>, Span>>>,
) {
    let ident = select! { Token::Ident(x) => x }.labelled("identifier");
    let semi = just(Token::Semicolon);

    let value = select! {
        Token::Float(v) => Prim::Float(v),
        Token::Int(v) => Prim::Int(v),
        Token::Uint(v) => Prim::Uint(v),
        Token::Char(v) => Prim::Char(v),
        Token::Bool(v) => Prim::Bool(v),
        Token::Unit => Prim::Unit,
    }
    .map(Value::Prim)
    .labelled("value");

    let string = select! { Token::Str(text) => text };
    let lit = value
        .map(|v| SyntaxExpr::Atom(Expr::Lit(v)))
        .or(string.map(|text| SyntaxExpr::Atom(Expr::Str(text))))
        .labelled("literal");

    let var = ident
        .map(|x| SyntaxExpr::Atom(Expr::Var(x)))
        .labelled("variable");

    let binder = just(Token::Opl)
        .to(OpAssoc::Left)
        .or(just(Token::Opr).to(OpAssoc::Right))
        .then(select! { Token::Int(v) => v })
        .map(|(assoc, precedence)| Fixity { assoc, precedence })
        .or_not()
        .then(ident.map_with(|name, e| Spanned::new(name, e.span())))
        .map(|(fixity, name)| name.map(|name| Binder { name, fixity }));
    let binding_head = binder.clone().then_ignore(just(Token::Assign));

    let mut let_rec_head = Recursive::declare();
    let mut expr = Recursive::declare();
    let mut initializer = Recursive::declare();
    let mut grouped = Recursive::declare();
    let mut inline = Recursive::declare();
    let mut op = Recursive::declare();
    let mut bare_guard = Recursive::declare();

    // Recovering with a placeholder inside a speculative branch turns the
    // failure into a secondary error, which is lost if the branch rewinds.
    let braced_expr = expr
        .clone()
        .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace))
        .labelled("block expression");

    let block = braced_expr
        .clone()
        .map_with(|expr, e| Spanned::new(SyntaxExpr::Block(Box::new(expr)), e.span()));

    let paren = parenthesized(grouped.clone())
        .map_with(|paren, e| match paren {
            Parenthesized::Empty => Spanned::new(
                SyntaxExpr::Atom(Expr::Lit(Value::Prim(Prim::Unit))),
                e.span(),
            ),
            Parenthesized::Group(expr) => Spanned::new(SyntaxExpr::Group(Box::new(expr)), e.span()),
            Parenthesized::Tuple(elements) => Spanned::new(SyntaxExpr::Tuple(elements), e.span()),
        })
        .labelled("parenthesized expression");

    let array = bracketed(expr.clone())
        .map_with(|elements, e| Spanned::new(SyntaxExpr::Array(elements), e.span()))
        .labelled("array literal");

    let dot = just(Token::Dot).map_with(|_, e| e.span());
    let dot_field = dot
        .clone()
        .then(ident.map_with(|name, e| Spanned::new(name, e.span())))
        // Must have no space between dot and field name to avoid ambiguity with operators.
        .filter(|(dot, field): &(Span, Spanned<&str>)| dot.end == field.span.start)
        .map(|(_, field)| field);

    let path = ident
        .then(
            dot_field
                .clone()
                .map(|field| field.value)
                .repeated()
                .collect(),
        )
        .map(|(root, fields)| PattPath { root, fields });

    let prefix = var
        .map_with(|expr, e| Spanned::new(expr, e.span()))
        .foldl_with(dot_field.clone().repeated(), |base, field, e| {
            apply_postfix(base, Postfix::Eval(Some(field)), e.span())
        });
    let part = select! { Token::InterpPart(text) => text }
        .map_with(|text, e| Spanned::new(SyntaxExpr::Atom(Expr::Str(text)), e.span()));
    let last = select! { Token::InterpEnd(text) => text }
        .map_with(|text, e| Spanned::new(SyntaxExpr::Atom(Expr::Str(text)), e.span()));
    let spec = select! { Token::InterpSpec(spec) => spec }.map_with(|spec, e| {
        Spanned::new(
            SyntaxExpr::Atom(Expr::Str(spec.to_owned().into())),
            e.span(),
        )
    });
    let entry = expr
        .clone()
        .then(spec)
        .map_with(|(value, spec), e| Spanned::new(SyntaxExpr::Tuple(vec![value, spec]), e.span()));
    let interpolated = prefix
        .then(part.then(entry).repeated().collect())
        .then(last)
        .map_with(|((prefix, fields), last), e| interpolation(prefix, fields, last, e.span()))
        .labelled("interpolated string")
        .boxed();

    let patt_lit = value.map(Patt::Lit).or(string.map(Patt::Str));

    let patt = recursive(|case_patt| {
        fn check_rest<'src>(
            fields: &[Spanned<Patt<'src>>],
        ) -> Result<(), Rich<'src, Token<'src>, Span>> {
            if let Some(duplicate) = fields.iter().filter(|p| p.value.is_rest()).nth(1) {
                return Err(Rich::custom(
                    duplicate.span,
                    "`..` can only appear once per pattern list",
                ));
            }
            Ok(())
        }

        let rest = dot
            .clone()
            .then(dot.clone())
            .filter(|(a, b)| a.end == b.start)
            .map_with(|_, e| Spanned::new(Patt::Rest, e.span()));
        let field = rest.clone().or(case_patt.clone()).boxed();
        let fields = field
            .clone()
            .separated_by(just(Token::Comma))
            .allow_trailing()
            .collect::<Vec<_>>()
            .delimited_by(just(Token::OpenParen), just(Token::CloseParen))
            .try_map(|p, span| {
                check_rest(&p)?;
                Ok(Spanned::new(p, span))
            })
            .boxed();
        let signature = fields.clone().try_map(|params, _| {
            if let Some(p) = params
                .value
                .iter()
                .find(|p| !sorted_binders(&p.value).is_empty())
            {
                return Err(Rich::custom(
                    p.span,
                    "Cannot bind to parameter inside a function signature pattern",
                ));
            }
            Ok(params)
        });
        let inline_tag = template_pattern(case_patt.clone()).try_map(|(params, pattern), _| {
            let template = build_template(params, pattern, None)?;
            Ok(TemplateTag::Inline(template.into()))
        });
        let template_tag = just(Token::Hash)
            .ignore_then(path.clone().map(TemplateTag::Named).or(inline_tag))
            .map(Patt::TemplateTag);
        let member = ident
            .map_with(|name, e| Spanned::new(name, e.span()))
            .then(just(Token::Assign).ignore_then(case_patt.clone()).or_not())
            .map(|(name, patt)| {
                (
                    name,
                    patt.unwrap_or_else(|| Spanned::new(Patt::Var(name.value.into()), name.span)),
                )
            })
            .boxed();
        let members = member
            .clone()
            .then_ignore(just(Token::Comma))
            .repeated()
            .collect::<Vec<_>>()
            .then(member.map(Some).or(rest.clone().to(None)).or_not())
            .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace))
            .try_map(|(mut entries, last), _| {
                let rest = matches!(last, Some(None));
                entries.extend(last.flatten());

                let mut seen = std::collections::HashSet::new();
                let mut fields = Vec::new();

                for (name, patt) in entries {
                    if !seen.insert(name.value) {
                        return Err(Rich::custom(name.span, "Duplicate struct member"));
                    }
                    fields.push((name.value, patt));
                }

                Ok(MemberPatts { fields, rest })
            })
            .boxed();
        let signature = signature
            .then(members.clone().or_not())
            .map(|(params, members)| Patt::FnSignature(params, members));
        let fn_pattern = just(Token::Fn).ignore_then(path.clone().map(Patt::FnName).or(signature));
        let member_pattern = just(Token::Ident("mod"))
            .ignore_then(
                path.clone().map(Patt::ModName).or(members
                    .clone()
                    .map(|m| Patt::Members(MemberTarget::Module, m))),
            )
            .or(just(Token::Wildcard)
                .ignore_then(members.clone())
                .map(|m| Patt::Members(MemberTarget::Any, m)));
        let r#struct = path
            .clone()
            .map(Some)
            .or(just(Token::Wildcard).to(None))
            .then(
                fields
                    .then(members.clone().or_not())
                    .or(members.map_with(|members, e| {
                        let span: Span = e.span();
                        (
                            Spanned::new(vec![Spanned::new(Patt::Rest, span)], span),
                            Some(members),
                        )
                    })),
            )
            .map(|(path, (args, members))| {
                Patt::Struct(StructPatt {
                    path,
                    args,
                    members,
                })
            })
            .labelled("struct pattern");
        let var = binder
            .clone()
            .map(|binder| Patt::Var(binder.value))
            .labelled("variable pattern");
        let wildcard = just(Token::Wildcard).to(Patt::Wildcard);
        let lit = patt_lit.clone().labelled("literal pattern");
        let paren = parenthesized(field.clone())
            .try_map(|paren, span| {
                Ok(match paren {
                    Parenthesized::Empty => Spanned::new(Patt::Lit(Value::Prim(Prim::Unit)), span),
                    Parenthesized::Group(patt) if matches!(patt.value, Patt::Rest) => {
                        Spanned::new(Patt::Tuple(vec![patt]), span)
                    }
                    Parenthesized::Group(patt) => patt,
                    Parenthesized::Tuple(elements) => {
                        check_rest(&elements)?;
                        Spanned::new(Patt::Tuple(elements), span)
                    }
                })
            })
            .labelled("parenthesized pattern");

        let alias = just(Token::As)
            .ignore_then(binder.clone())
            .labelled("pattern alias");
        let bound_rest = rest
            .clone()
            .then(alias.clone())
            .map_with(|(rest, binder), e| {
                Spanned::new(
                    Patt::Alias(AliasPatt {
                        binder,
                        patt: Box::new(rest),
                    }),
                    e.span(),
                )
            });
        let array = bracketed(bound_rest.or(field))
            .validate(|elements, e, emitter| {
                if let Err(error) = check_rest(&elements) {
                    emitter.emit(error);
                }
                Spanned::new(Patt::Array(elements), e.span())
            })
            .labelled("array pattern");

        let atom = choice((
            template_tag,
            fn_pattern,
            member_pattern,
            r#struct,
            var,
            wildcard,
            lit,
        ))
        .map_with(|patt, e| Spanned::new(patt, e.span()))
        .or(paren)
        .or(array);

        let union = atom
            .separated_by(just(Token::Ident("+")))
            .at_least(1)
            .collect::<Vec<_>>()
            .validate(|mut variants, e, emitter| {
                if variants.len() == 1 {
                    return variants.pop().unwrap();
                }

                let mut flattened = Vec::with_capacity(variants.len());
                for variant in variants {
                    match variant.value {
                        Patt::Union(inner) => flattened.extend(inner),
                        _ => {
                            if variant.value.union_path().is_none() {
                                emitter.emit(Rich::custom(
                                    variant.span,
                                    "Expected a named constructor pattern in a `+` union",
                                ));
                            }
                            flattened.push(variant);
                        }
                    }
                }
                check_alternative_binders(&flattened, |err| emitter.emit(err));
                Spanned::new(Patt::Union(flattened), e.span())
            })
            .boxed();

        union
            .separated_by(just(Token::Ident("|")))
            .at_least(1)
            .collect::<Vec<_>>()
            .validate(|mut alternatives, e, emitter| {
                if alternatives.len() == 1 {
                    return alternatives.pop().unwrap();
                }

                check_alternative_binders(&alternatives, |err| emitter.emit(err));
                Spanned::new(Patt::Or(alternatives), e.span())
            })
            .foldl_with(alias.repeated(), |patt, binder, e| {
                Spanned::new(
                    Patt::Alias(AliasPatt {
                        binder,
                        patt: Box::new(patt),
                    }),
                    e.span(),
                )
            })
            .labelled("pattern")
    })
    .boxed();

    // A leading brace still delimits the entire guard, even before a call.
    let template_guard = just(Token::If)
        .ignore_then(braced_expr.clone().or(bare_guard.clone()))
        .map(Box::new)
        .labelled("template guard");
    let template = just(Token::Hash)
        .ignore_then(template_pattern(patt.clone()))
        .then(template_guard.or_not())
        .try_map(|((params, pattern), guard), span| {
            let template = build_template(params, pattern, guard)?;
            Ok(Spanned::new(SyntaxExpr::Template(template.into()), span))
        })
        .labelled("template expression")
        .boxed();

    // Only omit a tail at a boundary of the surrounding expression.
    let tail_end = select! {
        Token::CloseParen | Token::CloseBracket | Token::CloseBrace |
        Token::Comma | Token::Semicolon | Token::InterpSpec(_) => (),
    }
    .rewind()
    .or(end());
    let unit = tail_end.map_with(|_, e| {
        Spanned::new(
            SyntaxExpr::Atom(Expr::Lit(Value::Prim(Prim::Unit))),
            e.span(),
        )
    });
    let module = just(Token::Ident("mod"))
        .ignore_then(
            expr.clone()
                .or(unit.clone())
                .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace)),
        )
        .validate(|body, e, emitter| {
            let tail = SyntaxExpr::module_tail(&body);
            if !matches!(
                tail.value,
                SyntaxExpr::Atom(Expr::Lit(Value::Prim(Prim::Unit)))
            ) {
                emitter.emit(Rich::custom(
                    tail.span,
                    "Module must end with `unit` or an omitted tail",
                ));
            }
            Spanned::new(SyntaxExpr::Mod(Box::new(body)), e.span())
        })
        .boxed();
    let unbraced_atom = choice((
        module.clone(),
        interpolated,
        lit.or(var).map_with(|expr, e| Spanned::new(expr, e.span())),
        template.clone(),
        paren,
        array,
    ))
    .boxed();

    let atom = unbraced_atom.clone().or(block.clone());

    let dot_suffix = dot_field
        .map(|field| Postfix::Eval(Some(field)))
        .or(dot.to(Postfix::Eval(None)));

    let call_suffix = expr
        .clone()
        .separated_by(just(Token::Comma))
        .allow_trailing()
        .collect::<Vec<_>>()
        .delimited_by(just(Token::OpenParen), just(Token::CloseParen))
        .map_with(|args, e| Postfix::Call(Spanned::new(args, e.span())))
        .boxed();
    let postfix = |call_suffix: Boxed<'toks, 'toks, I, Postfix<'src>, _>| {
        let suffix = call_suffix.or(dot_suffix.clone());
        atom.clone()
            .then(suffix.clone().or_not())
            .validate(|(operand, first), e, emitter| {
                let Some(first) = first else {
                    return operand;
                };
                if let Postfix::Call(args) = &first
                    && let SyntaxExpr::Template(template) = &operand.value
                    && !template.is_shorthand()
                {
                    emitter.emit(Rich::custom(
                        args.span,
                        "Parenthesize an explicit template literal before calling it",
                    ));
                }
                apply_postfix(operand, first, e.span())
            })
            .foldl_with(suffix.repeated(), |operand, suffix, e| {
                apply_postfix(operand, suffix, e.span())
            })
            .labelled("postfix expression")
    };

    let self_alias = just(Token::As)
        .ignore_then(ident.map_with(|name, e| Spanned::new(name, e.span())))
        .labelled("instance alias");

    let fn_parts = just(Token::Fn)
        .ignore_then(
            patt.clone()
                .separated_by(just(Token::Comma))
                .allow_trailing()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::OpenParen), just(Token::CloseParen))
                .map_with(|params, e| Spanned::new(params, e.span())),
        )
        .then(self_alias.or_not())
        .validate(|(params, alias), _, emitter| {
            if let Some(alias) = alias {
                let mut duplicate = false;
                for param in &params.value {
                    param
                        .value
                        .visit_binders(&mut |b| duplicate |= b.name == alias.value);
                }
                if duplicate {
                    emitter.emit(Rich::custom(
                        alias.span,
                        "Instance alias conflicts with a parameter",
                    ));
                }
            }
            (params, alias.map(|name| name.value))
        })
        // The function's own braces introduce its field scope and end the body.
        // In particular, a following `(` is not a call on that block.
        .then(
            braced_expr
                .clone()
                .or(just(Token::OpenBrace).not().ignore_then(inline.clone())),
        )
        .labelled("function expression");

    let r#fn = fn_parts
        .map_with(|((params, self_name), body), e| {
            Spanned::new(
                SyntaxExpr::Fn(FnExpr {
                    self_name,
                    params,
                    body: Box::new(body),
                }),
                e.span(),
            )
        })
        .boxed();

    let let_patt = just(Token::Let).ignore_then(patt.clone());
    let let_head = let_patt.clone().then_ignore(just(Token::Assign));

    let before_else = nested_delimiters(
        Token::OpenBrace,
        Token::CloseBrace,
        [
            (Token::OpenParen, Token::CloseParen),
            (Token::OpenBracket, Token::CloseBracket),
        ],
        |_| (),
    )
    .then_ignore(just(Token::Else));
    let op_atom = unbraced_atom.or(before_else.not().ignore_then(block.clone()));
    let op_chain =
        |operand: Boxed<'toks, 'toks, I, Spanned<SyntaxExpr<'src>>, _>,
         operator: Boxed<'toks, 'toks, I, Spanned<SyntaxExpr<'src>>, _>| {
            operand
                .clone()
                .then(
                    operator
                        .then(operand)
                        .map(|(op, rhs)| OpStep { op, rhs })
                        .repeated()
                        .collect::<Vec<_>>(),
                )
                .map_with(|(first, rest), e| {
                    if rest.is_empty() {
                        first
                    } else {
                        Spanned::new(
                            SyntaxExpr::Ops(Ops {
                                first: Box::new(first),
                                rest,
                            }),
                            e.span(),
                        )
                    }
                })
        };
    op.define(op_chain(inline.clone().boxed(), op_atom.clone().boxed()));

    let arm_arrow = just(Token::Ident("=>"));
    let arm_op_atom = op_atom.filter(|op| !matches!(op.value, SyntaxExpr::Atom(Expr::Var("=>"))));
    // Share this chain so a template nested in a case arm guard leaves `=>` for the arm parser.
    bare_guard.define(op_chain(
        inline.clone().boxed(),
        arm_op_atom.clone().boxed(),
    ));
    let guard = just(Token::If)
        .ignore_then(bare_guard)
        .map(Box::new)
        .labelled("case arm guard");
    let case_arm_head = patt.then(guard.or_not()).then_ignore(arm_arrow).boxed();
    // A new arm can start with `(` or a token that could be an infix operator.
    // Leave its pattern for the arm parser, rather than taking it as a suffix.
    let before_arm = case_arm_head.clone().ignored();
    let arm_postfix = postfix(
        just(Token::OpenParen)
            .rewind()
            .ignore_then(before_arm.clone().not())
            .ignore_then(call_suffix.clone())
            .boxed(),
    );
    let mut arm_inline = Recursive::declare();
    let arm_op = op_chain(
        arm_inline.clone().boxed(),
        before_arm.clone().not().ignore_then(arm_op_atom).boxed(),
    );
    let arm_body = arm_op
        .then_ignore(just(Token::Comma).or(just(Token::CloseBrace).rewind()))
        .or(block.then_ignore(before_arm.rewind()));
    let case_arm = case_arm_head
        .then(arm_body)
        .map(|((patt, guard), body)| CaseArm {
            patt,
            guard,
            body: Box::new(body),
        })
        .labelled("case expression arm");

    let case = just(Token::Case)
        .ignore_then(inline.clone())
        .then(
            case_arm
                .repeated()
                .at_least(1)
                .collect::<Vec<_>>()
                .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace))
                .map_with(|arms, e| Spanned::new(arms, e.span())),
        )
        .map_with(|(scrutinee, arms), e| {
            Spanned::new(
                SyntaxExpr::Case(Case {
                    scrutinee: Box::new(scrutinee),
                    arms,
                }),
                e.span(),
            )
        })
        .labelled("case expression");

    let r#if = recursive(|nested_if| {
        just(Token::If)
            .ignore_then(expr.clone())
            .then(braced_expr.clone())
            .then(just(Token::Else).ignore_then(braced_expr.or(nested_if)))
            .map_with(|((condition, then_branch), else_branch), e| {
                Spanned::new(
                    SyntaxExpr::If(If {
                        condition: Box::new(condition),
                        then_branch: Box::new(then_branch),
                        else_branch: Box::new(else_branch),
                    }),
                    e.span(),
                )
            })
            .labelled("if expression")
    });

    let misplaced_import = just(Token::Import).try_map_with(|_, e| {
        Err(Rich::custom(
            e.span(),
            "`import` declarations must appear before any bindings or expressions",
        ))
    });
    arm_inline.define(choice((
        misplaced_import.clone(),
        arm_postfix,
        r#fn.clone(),
        case.clone(),
        r#if.clone(),
    )));
    inline.define(choice((
        misplaced_import,
        postfix(call_suffix),
        r#fn.clone(),
        case,
        r#if,
    )));

    let let_init = let_head
        .clone()
        .then(initializer.clone())
        .then_ignore(semi.clone());
    let bind_init = let_patt
        .then(just(Token::BindArrow).map_with(|_, e| e.span()))
        .then(initializer.clone())
        .then_ignore(semi.clone());

    let bind = |patt, arrow, action, body, span| {
        Spanned::new(
            SyntaxExpr::LetBind(LetBind {
                patt: Box::new(patt),
                arrow,
                action: Box::new(action),
                body: Box::new(body),
            }),
            span,
        )
    };

    let rec_binding = binding_head
        .then(r#fn.or(template).or(module))
        .map(|(binder, init)| RecBinding { binder, init });

    let_rec_head.define(
        just(Token::Let).ignore_then(
            rec_binding
                .separated_by(semi.clone())
                .at_least(1)
                .allow_trailing()
                .collect::<Vec<_>>()
                .delimited_by(just(Token::OpenBrace), just(Token::CloseBrace))
                .then_ignore(semi.clone().or_not())
                .validate(|bindings, _, emitter| {
                    let mut names = std::collections::HashMap::new();
                    for binding in &bindings {
                        let Spanned {
                            value: Binder { name, .. },
                            span,
                        } = binding.binder;
                        let previous = names.insert(name, Some(&binding.init.value));
                        if let Some(Some(first)) = previous
                            && first.pairs_with(&binding.init.value)
                        {
                            names.insert(name, None);
                        } else if previous.is_some() {
                            emitter.emit(Rich::custom(
                                span,
                                format!("Duplicate name `{name}` in recursive let group"),
                            ));
                        }
                    }
                    bindings
                }),
        ),
    );

    let let_forms = |body: Recursive<_>| {
        let let_body = body.clone().or(unit.clone());
        let r#let = let_init
            .clone()
            .then(let_body.clone())
            .map_with(|((patt, init), body), e| {
                Spanned::new(
                    SyntaxExpr::Let(Let {
                        patt: Box::new(patt),
                        init: Box::new(init),
                        body: Box::new(body),
                    }),
                    e.span(),
                )
            })
            .labelled("let expression");
        let let_bind = bind_init
            .clone()
            .then(body)
            .map_with(move |(((patt, arrow), action), body), e| {
                bind(patt, arrow, action, body, e.span())
            })
            .labelled("let bind expression");
        let let_rec = let_rec_head
            .clone()
            .then(let_body)
            .map_with(|(bindings, body), e| {
                Spanned::new(
                    SyntaxExpr::LetRec(LetRec {
                        bindings,
                        body: Box::new(body),
                    }),
                    e.span(),
                )
            })
            .labelled("recursive let expression");
        (r#let, let_bind, let_rec)
    };

    // In an initializer, an ungrouped semicolon ends the initializer, even
    // when it follows the body of a nested let.
    let (init_let, init_bind, init_rec) = let_forms(initializer.clone());
    initializer.define(choice((op.clone(), init_let, init_bind, init_rec)).labelled("expression"));

    let sequenced = op
        .then(
            semi.clone()
                .map_with(|_, e| e.span())
                .then(expr.clone())
                .or_not(),
        )
        .map_with(move |(action, tail), e| match tail {
            Some((semi, body)) => bind(
                Spanned::new(Patt::Wildcard, semi),
                semi,
                action,
                body,
                e.span(),
            ),
            None => action,
        })
        .boxed();

    let (r#let, let_bind, let_rec) = let_forms(expr.clone());
    grouped.define(sequenced.clone().or(let_bind.clone()));
    expr.define(choice((sequenced, r#let, let_bind, let_rec)).labelled("expression"));

    let let_item = let_head
        .then(initializer)
        .then_ignore(semi.or_not())
        .then_ignore(end())
        .map(|(patt, init)| ReplItem::Let(LetItem { patt, init }))
        .labelled("let item");

    let let_rec_item = let_rec_head
        .then_ignore(end())
        .map(ReplItem::LetRec)
        .labelled("recursive let item");

    let item = choice((let_item, let_rec_item, expr.clone().map(ReplItem::Expr)));

    (expr, item)
}

#[cfg(test)]
mod tests {
    use ariadne::{Color, Label, Report, ReportKind, sources};

    use super::*;

    use crate::lang::lex;

    fn spanned<T: Clone>(value: T) -> Spanned<T> {
        Spanned::new(value, 0..0)
    }

    fn atom(expr: Expr<'_>) -> Spanned<SyntaxExpr<'_>> {
        spanned(SyntaxExpr::Atom(expr))
    }

    fn ops<'src>(
        first: Spanned<SyntaxExpr<'src>>,
        rest: Vec<(&'src str, Spanned<SyntaxExpr<'src>>)>,
    ) -> Spanned<SyntaxExpr<'src>> {
        spanned(SyntaxExpr::Ops(Ops {
            first: Box::new(first),
            rest: rest
                .into_iter()
                .map(|(op, rhs)| OpStep {
                    op: atom(Expr::Var(op)),
                    rhs,
                })
                .collect(),
        }))
    }

    fn var(name: &str) -> Spanned<SyntaxExpr<'_>> {
        atom(Expr::Var(name))
    }

    fn int(value: i64) -> Spanned<SyntaxExpr<'static>> {
        atom(Expr::Lit(Value::Prim(Prim::Int(value))))
    }

    fn call<'src>(
        callee: Spanned<SyntaxExpr<'src>>,
        args: Vec<Spanned<SyntaxExpr<'src>>>,
    ) -> Spanned<SyntaxExpr<'src>> {
        spanned(SyntaxExpr::Call(Call {
            origin: CallOrigin::Ordinary,
            callee: Box::new(callee),
            args: spanned(args),
        }))
    }

    fn evaluate(operand: Spanned<SyntaxExpr<'_>>) -> Spanned<SyntaxExpr<'_>> {
        spanned(SyntaxExpr::Eval(Eval::new(operand, None)))
    }

    fn field<'src>(
        operand: Spanned<SyntaxExpr<'src>>,
        name: &'src str,
    ) -> Spanned<SyntaxExpr<'src>> {
        spanned(SyntaxExpr::Eval(Eval::new(operand, Some(spanned(name)))))
    }

    fn group(expr: Spanned<SyntaxExpr<'_>>) -> Spanned<SyntaxExpr<'_>> {
        spanned(SyntaxExpr::Group(Box::new(expr)))
    }

    fn block(expr: Spanned<SyntaxExpr<'_>>) -> Spanned<SyntaxExpr<'_>> {
        spanned(SyntaxExpr::Block(Box::new(expr)))
    }

    fn function<'src>(
        params: Vec<&'src str>,
        body: Spanned<SyntaxExpr<'src>>,
    ) -> Spanned<SyntaxExpr<'src>> {
        spanned(SyntaxExpr::Fn(FnExpr {
            self_name: None,
            params: spanned(params.into_iter().map(Into::into).collect()),
            body: Box::new(body),
        }))
    }

    fn case<'src>(
        scrutinee: Spanned<SyntaxExpr<'src>>,
        arms: Vec<(Patt<'src>, Spanned<SyntaxExpr<'src>>)>,
    ) -> Spanned<SyntaxExpr<'src>> {
        spanned(SyntaxExpr::Case(Case {
            scrutinee: Box::new(scrutinee),
            arms: spanned(
                arms.into_iter()
                    .map(|(patt, body)| CaseArm {
                        patt: spanned(patt),
                        guard: None,
                        body: Box::new(body),
                    })
                    .collect(),
            ),
        }))
    }

    fn struct_patt<'src>(name: &'src str, args: Vec<Spanned<Patt<'src>>>) -> Patt<'src> {
        Patt::Struct(StructPatt {
            members: None,
            path: Some(name.into()),
            args: spanned(args),
        })
    }

    fn binding<'src>(
        fixity: Option<Fixity>,
        name: &'src str,
        init: Spanned<SyntaxExpr<'src>>,
        body: Spanned<SyntaxExpr<'src>>,
    ) -> Spanned<SyntaxExpr<'src>> {
        spanned(SyntaxExpr::Let(Let {
            patt: Box::new(spanned(Patt::Var(Binder { name, fixity }))),
            init: Box::new(init),
            body: Box::new(body),
        }))
    }

    macro_rules! assert_parse {
        ($src:expr, $expected:expr $(,)?) => {
            let src = $src;

            let toks = lex::lexer().parse(src).unwrap();

            let (expr, _) = expr_and_item_parsers();
            let (ast, errs) = expr
                .parse(
                    toks.as_slice()
                        .map((src.len()..src.len()).into(), Spanned::as_parts),
                )
                .into_output_errors();

            let has_errors = !errs.is_empty();
            errs.into_iter()
                .map(|e| e.map_token(|tok| tok.to_string()))
                .for_each(|e| {
                    Report::build(ReportKind::Error, ("src", e.span().into_range()))
                        .with_config(
                            ariadne::Config::new().with_index_type(ariadne::IndexType::Byte),
                        )
                        .with_message(e.to_string())
                        .with_label(
                            Label::new(("src", e.span().into_range()))
                                .with_message(e.reason().to_string())
                                .with_color(Color::Red),
                        )
                        .with_labels(e.contexts().map(|(label, span)| {
                            Label::new(("src", span.into_range()))
                                .with_message(format!("while parsing this {label}"))
                                .with_color(Color::Yellow)
                        }))
                        .finish()
                        .print(sources([("src", src)]))
                        .unwrap()
                });

            assert!(!has_errors, "Unexpected parse errors in {src:?}");
            let ast = ast.unwrap();
            let expected = $expected;

            assert!(
                ast.spanless_eq(&expected),
                "AST does not match expected:\nExpected: {expected:?}\nGot: {ast:?}\nTokens: {toks:?}"
            );
        };
    }

    #[test]
    fn interpolation_lowers_to_an_ordinary_call() {
        use crate::lang::tests::parse_expr;

        let expected = parse_expr(
            r##"custom.show(["Hi ", "", "!"].iter()., [(name, ""), (n, "#x")].iter().)."##,
        )
        .unwrap();
        assert_parse!(r#"custom.show"Hi {name}{n, #x}!""#, expected);
        assert!(parse_expr(r#"$"{}""#).is_err());
    }

    #[test]
    fn test_if_expression() {
        assert_parse!(
            "if n < 3 { n + 1 } else { let n = 0; n }",
            spanned(SyntaxExpr::If(If {
                condition: Box::new(ops(var("n"), vec![("<", int(3))])),
                then_branch: Box::new(ops(var("n"), vec![("+", int(1))])),
                else_branch: Box::new(binding(None, "n", int(0), var("n"))),
            })),
        );
    }

    #[test]
    fn test_if_requires_braced_bodies_and_final_else() {
        for src in [
            "if true { 1 }",
            "if true { 1 } else",
            "if true 1 else { 2 }",
            "if true { 1 } else 2",
            "if true { 1 } else if false { 2 }",
        ] {
            let tokens = lex::lexer().parse(src).unwrap();
            let (expr, _) = expr_and_item_parsers();
            assert!(
                expr.parse(
                    tokens
                        .as_slice()
                        .map((src.len()..src.len()).into(), Spanned::as_parts),
                )
                .has_errors(),
                "{src}",
            );
        }
    }

    #[test]
    fn literals_and_identifiers_become_atoms() {
        assert_parse!("42", int(42));
        assert_parse!("-2.5", atom(Expr::Lit(Value::Prim(Prim::Float(-2.5)))));
        assert_parse!("foo", atom(Expr::Var("foo")));
    }

    #[test]
    fn test_call_no_args_parentheses() {
        assert_parse!("foo()", call(var("foo"), vec![]));
    }

    #[test]
    fn test_eval() {
        assert_parse!("bar.", evaluate(var("bar")));
    }

    #[test]
    fn test_field_access_chains_with_calls_and_force() {
        assert_parse!(
            "foo(1).method(2)..value",
            field(
                evaluate(call(
                    field(call(var("foo"), vec![int(1)]), "method"),
                    vec![int(2)]
                )),
                "value",
            ),
        );
        assert_parse!(
            "foo().field + bar().other",
            ops(
                field(call(var("foo"), vec![]), "field"),
                vec![("+", field(call(var("bar"), vec![]), "other"))],
            ),
        );
        assert_parse!(
            "foo().\nadd 1",
            ops(evaluate(call(var("foo"), vec![])), vec![("add", int(1))]),
        );
    }

    #[test]
    fn test_call_multiple_arg_types() {
        assert_parse!(
            "foo(1, 2.0, bar)",
            call(
                var("foo"),
                vec![
                    int(1),
                    atom(Expr::Lit(Value::Prim(Prim::Float(2.0)))),
                    var("bar"),
                ],
            ),
        );
    }

    #[test]
    fn test_call_single_int_arg() {
        assert_parse!("bar(42)", call(var("bar"), vec![int(42)]));
    }

    #[test]
    fn test_tuple_parentheses_and_call_arguments() {
        let singleton = spanned(SyntaxExpr::Tuple(vec![var("x")]));
        assert_parse!("()", atom(Expr::Lit(Value::Prim(Prim::Unit))));
        assert_parse!("(x)", group(var("x")));
        assert_parse!("(x,)", singleton.clone());
        assert_parse!(
            "(x, (y),)",
            spanned(SyntaxExpr::Tuple(vec![var("x"), group(var("y"))]))
        );
        assert_parse!("f(x,)", call(var("f"), vec![var("x")]));
        assert_parse!("f((x,))", call(var("f"), vec![singleton]));
    }

    #[test]
    fn array_literals_accept_empty_and_trailing_comma_lists() {
        let empty = spanned(SyntaxExpr::Array(vec![]));
        assert_parse!("[]", empty.clone());
        assert_parse!("[x]", spanned(SyntaxExpr::Array(vec![var("x")])));
        assert_parse!("[x,[],]", spanned(SyntaxExpr::Array(vec![var("x"), empty])));
    }

    #[test]
    fn array_patterns_reject_a_second_rest() {
        for (src, duplicate) in [
            ("let [.., .. as tail] = []; unit", ".. as tail"),
            ("let [.. as head, ..] = []; unit", ".."),
        ] {
            let toks = lex::lexer().parse(src).unwrap();
            let (expr, _) = expr_and_item_parsers();
            let errors = expr
                .parse(
                    toks.as_slice()
                        .map((src.len()..src.len()).into(), Spanned::as_parts),
                )
                .into_errors();
            assert!(
                errors.iter().any(|error| {
                    error.reason().to_string() == "`..` can only appear once per pattern list"
                        && error.span().end == src.find(']').unwrap()
                        && &src[error.span().into_range()] == duplicate
                }),
                "{errors:?}"
            );
        }
    }

    #[test]
    fn test_call_chained_calls() {
        assert_parse!(
            "foo(bar)(baz)",
            call(call(var("foo"), vec![var("bar")]), vec![var("baz")]),
        );
    }

    #[test]
    fn test_call_and_eval_chain() {
        assert_parse!(
            "foo(bar).().",
            evaluate(call(evaluate(call(var("foo"), vec![var("bar")])), vec![])),
        );
    }

    #[test]
    fn test_call_nested_call_as_arg() {
        assert_parse!(
            "foo(bar, baz(42))",
            call(
                var("foo"),
                vec![var("bar"), call(var("baz"), vec![int(42)])]
            ),
        );
    }

    #[test]
    fn test_fn_no_params_block_body() {
        assert_parse!("fn() { 42 }", function(vec![], int(42)));
    }

    #[test]
    fn test_fn_single_param_expr_body() {
        assert_parse!("fn(x) x", function(vec!["x"], var("x")));
    }

    #[test]
    fn test_fn_instance_alias() {
        assert_parse!(
            "fn(x) as this { this.x }",
            spanned(SyntaxExpr::Fn(FnExpr {
                self_name: Some("this"),
                params: spanned(vec![spanned(Patt::Var("x".into()))]),
                body: Box::new(field(var("this"), "x")),
            })),
        );
        assert!(parse_repl_item("fn() as { unit }").is_err());
    }

    #[test]
    fn test_fn_instance_alias_cannot_rebind_a_parameter() {
        let src = "fn((this, _)) as this { unit }";
        let toks = lex::lexer().parse(src).unwrap();
        let (expr, _) = expr_and_item_parsers();
        let errors = expr
            .parse(
                toks.as_slice()
                    .map((src.len()..src.len()).into(), Spanned::as_parts),
            )
            .into_errors();
        let alias = src.rfind("this").unwrap();
        assert!(
            errors.iter().any(|error| {
                error.span().into_range() == (alias..alias + "this".len())
                    && error.to_string() == "Instance alias conflicts with a parameter"
            }),
            "{errors:?}"
        );
    }

    #[test]
    fn test_fn_nested_block_body() {
        assert_parse!(
            "fn(x) { fn(y) x(y) }",
            function(
                vec!["x"],
                function(vec!["y"], call(var("x"), vec![var("y")]))
            ),
        );
    }

    #[test]
    fn test_fn_nested_expr_body() {
        assert_parse!(
            "fn(x) fn(y) x(y)",
            function(
                vec!["x"],
                function(vec!["y"], call(var("x"), vec![var("y")]))
            ),
        );
    }

    #[test]
    fn test_fn_multiple_params_block_body() {
        assert_parse!(
            "fn(x, y) { x(y) }",
            function(vec!["x", "y"], call(var("x"), vec![var("y")])),
        );
    }

    #[test]
    fn test_braced_fn_leaves_parenthesized_let_continuation() {
        for src in [
            "let opl 1 sub = fn(a, b) { a - b };(10 sub 3) sub 2",
            "let opl 1 sub = fn(a, b) { a - b };\n(10 sub 3) sub 2",
        ] {
            assert_parse!(
                src,
                binding(
                    Some(Fixity {
                        assoc: OpAssoc::Left,
                        precedence: 1,
                    }),
                    "sub",
                    function(vec!["a", "b"], ops(var("a"), vec![("-", var("b"))])),
                    ops(
                        group(ops(int(10), vec![("sub", int(3))])),
                        vec![("sub", int(2))],
                    ),
                ),
            );
        }
    }

    #[test]
    fn test_grouped_anonymous_fn_can_be_called() {
        assert_parse!(
            "(fn(x) { x })(42).",
            evaluate(call(group(function(vec!["x"], var("x"))), vec![int(42)])),
        );
    }

    #[test]
    fn test_case_single_arm_lit_pattern() {
        assert_parse!(
            "case x { 42 => y }",
            case(
                var("x"),
                vec![(Patt::Lit(Value::Prim(Prim::Int(42))), var("y"))]
            ),
        );
    }

    #[test]
    fn test_case_single_arm_var_pattern() {
        assert_parse!(
            "case x { y => z }",
            case(var("x"), vec![(Patt::Var("y".into()), var("z"))]),
        );
    }

    #[test]
    fn test_case_single_arm_struct_pattern() {
        assert_parse!(
            "case x { y(z) => w }",
            case(
                var("x"),
                vec![(
                    struct_patt("y", vec![spanned(Patt::Var("z".into()))]),
                    var("w")
                )]
            ),
        );
    }

    #[test]
    fn test_case_tuple_pattern() {
        assert_parse!(
            "case x { ((), ((y),),) => y }",
            case(
                var("x"),
                vec![(
                    Patt::Tuple(vec![
                        spanned(Patt::Lit(Value::Prim(Prim::Unit))),
                        spanned(Patt::Tuple(vec![spanned(Patt::Var("y".into()))])),
                    ]),
                    var("y"),
                )],
            ),
        );
    }

    #[test]
    fn test_alias_binds_less_tightly_than_alternation_and_union() {
        let alias = |patt| {
            Patt::Alias(AliasPatt {
                binder: spanned("tag".into()),
                patt: Box::new(spanned(patt)),
            })
        };
        let zero = Patt::Lit(Value::Prim(Prim::Int(0)));
        let one = Patt::Lit(Value::Prim(Prim::Int(1)));
        assert_parse!(
            "case x { (0 as tag) | (1 as tag) => tag, _ => 2 }",
            case(
                var("x"),
                vec![
                    (
                        Patt::Or(vec![
                            spanned(alias(zero.clone())),
                            spanned(alias(one.clone()))
                        ]),
                        var("tag")
                    ),
                    (Patt::Wildcard, int(2)),
                ],
            ),
        );
        assert_parse!(
            "case x { 0 | 1 as tag => tag }",
            case(
                var("x"),
                vec![(
                    alias(Patt::Or(vec![spanned(zero), spanned(one)])),
                    var("tag")
                )],
            ),
        );
        let a = struct_patt("A", vec![]);
        let b = struct_patt("B", vec![]);
        assert_parse!(
            "case x { (A() as tag) + (B() as tag) => tag }",
            case(
                var("x"),
                vec![(
                    Patt::Union(vec![spanned(alias(a.clone())), spanned(alias(b.clone()))]),
                    var("tag")
                )],
            ),
        );
        assert_parse!(
            "case x { A() + B() as tag => tag }",
            case(
                var("x"),
                vec![(alias(Patt::Union(vec![spanned(a), spanned(b)])), var("tag"))],
            ),
        );
    }

    #[test]
    fn test_case_multiple_arms() {
        assert_parse!(
            "
            case x {
                w => 42,
                42 => x,
                y(z) => f(z)
            }
            ",
            case(
                var("x"),
                vec![
                    (Patt::Var("w".into()), int(42)),
                    (Patt::Lit(Value::Prim(Prim::Int(42))), var("x")),
                    (
                        struct_patt("y", vec![spanned(Patt::Var("z".into()))]),
                        call(var("f"), vec![var("z")]),
                    ),
                ],
            ),
        );
    }

    #[test]
    fn test_case_op() {
        assert_parse!(
            "case (x + y) { 42 => z }",
            case(
                group(ops(var("x"), vec![("+", var("y"))])),
                vec![(Patt::Lit(Value::Prim(Prim::Int(42))), var("z"))]
            ),
        );
    }

    #[test]
    fn test_op_simple_addition() {
        assert_parse!(
            "x + y",
            ops(atom(Expr::Var("x")), vec![("+", atom(Expr::Var("y")))]),
        );
    }

    #[test]
    fn test_op_chain_stays_flat() {
        assert_parse!(
            "x + y * z",
            ops(
                atom(Expr::Var("x")),
                vec![("+", atom(Expr::Var("y"))), ("*", atom(Expr::Var("z")))],
            ),
        );
    }

    #[test]
    fn test_op_parentheses_preserve_grouping() {
        let (x, y, z) = (
            atom(Expr::Var("x")),
            atom(Expr::Var("y")),
            atom(Expr::Var("z")),
        );
        assert_parse!(
            "(x + y) * z",
            ops(
                group(ops(x.clone(), vec![("+", y.clone())])),
                vec![("*", z.clone())]
            ),
        );
        let grouped_rhs = group(ops(y, vec![("+", z)]));
        assert_parse!("x * (y + z)", ops(x, vec![("*", grouped_rhs)]));
    }

    #[test]
    fn test_postfix_expressions_bind_more_tightly_than_operators() {
        let (two, three, four) = (int(2), int(3), int(4));
        let call_id = |arg| evaluate(call(var("id"), vec![arg]));
        assert_parse!(
            "2 * id(3). + id(4).",
            ops(
                two.clone(),
                vec![("*", call_id(three.clone())), ("+", call_id(four.clone()))],
            ),
        );
        assert_parse!(
            "id(2 * 3 + 4).",
            call_id(ops(two, vec![("*", three), ("+", four)],)),
        );
    }

    #[test]
    fn test_let_simple_int_assignment() {
        assert_parse!(
            "
            let x = 42;
            x
            ",
            binding(None, "x", int(42), var("x")),
        );
    }

    #[test]
    fn test_let_simple_var_assignment() {
        assert_parse!(
            "
            let x = y;
            y
            ",
            binding(None, "x", var("y"), var("y")),
        );
    }

    #[test]
    fn test_let_block_assignment_and_usage() {
        assert_parse!(
            "
            let x = {
                let y = 42;
                y
            };
            x
            ",
            binding(
                None,
                "x",
                block(binding(None, "y", int(42), var("y"))),
                var("x"),
            ),
        );
    }

    #[test]
    fn test_let_with_op_assoc_and_precedence() {
        assert_parse!(
            "
            let opl 0 x = 42;
            let opr 1 y = x;
            y
            ",
            binding(
                Some(Fixity {
                    assoc: OpAssoc::Left,
                    precedence: 0
                }),
                "x",
                int(42),
                binding(
                    Some(Fixity {
                        assoc: OpAssoc::Right,
                        precedence: 1
                    }),
                    "y",
                    var("x"),
                    var("y"),
                ),
            ),
        );
    }

    #[test]
    fn test_recursive_let_parses_semicolon_separated_bindings() {
        assert_parse!(
            "let { first = fn(n) later; opl 4 left = fn(a, b) { a };
                    opr 2 later = fn(a, b) b; }; first",
            spanned(SyntaxExpr::LetRec(LetRec {
                bindings: vec![
                    RecBinding {
                        binder: spanned("first".into()),
                        init: function(vec!["n"], var("later")),
                    },
                    RecBinding {
                        binder: spanned(Binder {
                            name: "left",
                            fixity: Some(Fixity {
                                assoc: OpAssoc::Left,
                                precedence: 4
                            })
                        }),
                        init: function(vec!["a", "b"], var("a")),
                    },
                    RecBinding {
                        binder: spanned(Binder {
                            name: "later",
                            fixity: Some(Fixity {
                                assoc: OpAssoc::Right,
                                precedence: 2
                            })
                        }),
                        init: function(vec!["a", "b"], var("b")),
                    },
                ],
                body: Box::new(var("first")),
            })),
        );
    }

    #[test]
    fn test_recursive_let_rejects_invalid_groups() {
        for src in [
            "let {} unit",
            "let { f = 42 } unit",
            "let { f = other } unit",
            "let { T = #(x) (x, 0)(42) } unit",
            "let { f = fn() { unit } g = fn() unit } unit",
            "let { f = fn() unit, g = fn() unit } unit",
        ] {
            let toks = lex::lexer().parse(src).unwrap();
            let (expr, _) = expr_and_item_parsers();
            assert!(
                expr.parse(
                    toks.as_slice()
                        .map((src.len()..src.len()).into(), Spanned::as_parts)
                )
                .has_errors(),
                "{src}"
            );
        }
    }

    #[test]
    fn test_recursive_let_reports_duplicate_at_second_name() {
        let src = "let { f = fn() unit; opr 2 f = #(a, b) (a, b) } unit";
        let duplicate = src.find("f = #").unwrap();
        let toks = lex::lexer().parse(src).unwrap();
        let (expr, _) = expr_and_item_parsers();
        let errors = expr
            .parse(
                toks.as_slice()
                    .map((src.len()..src.len()).into(), Spanned::as_parts),
            )
            .into_errors();
        assert!(
            errors.iter().any(|error| {
                error.span().into_range() == (duplicate..duplicate + 1)
                    && error.to_string().contains("Duplicate name `f`")
            }),
            "{errors:?}"
        );
    }

    #[test]
    fn test_recursive_let_allows_shadowing_across_group_boundaries() {
        let src = "let f = 0; let { f = fn() { let { f = fn() 1 } f } } let f = 2; f";
        let toks = lex::lexer().parse(src).unwrap();
        let (expr, _) = expr_and_item_parsers();
        expr.parse(
            toks.as_slice()
                .map((src.len()..src.len()).into(), Spanned::as_parts),
        )
        .unwrap();
    }

    fn parse_error(src: &str) -> Diagnostic {
        let tokens = lex::lexer().parse(src).unwrap();
        let eof = (src.len()..src.len()).into();
        let (expr, _) = expr_and_item_parsers();
        let errors = with_imports(expr)
            .parse(tokens.as_slice().map(eof, Spanned::as_parts))
            .into_errors();
        let mut errors = diagnostics(&tokens, eof, errors);
        assert_eq!(errors.len(), 1, "{src}: {errors:?}");
        errors.pop().unwrap()
    }

    #[test]
    fn missing_paren_in_later_declaration_marks_both_delimiters() {
        let src = "let x = 1;\nlet parse = fn(c) {\n    1 | (if c == '#' { 1 } else { 0 }\n};";
        let error = parse_error(src);
        let open = src.find("(if").unwrap();
        let close = src.rfind('}').unwrap();
        assert_eq!(error.primary_span, (close..close + 1).into());
        assert_eq!(error.message, "Expected `)`, found `}`");
        assert_eq!(error.related_labels.len(), 1);
        assert_eq!(error.related_labels[0].span, (open..open + 1).into());
    }

    #[test]
    fn delimiter_errors_use_the_innermost_unmatched_opener() {
        for (src, opener, expected) in [
            ("f([1, (2), 3)", '[', ']'),
            ("import std.{ops]", '{', '}'),
            ("fn() { [\"}\", 2 // ]\n", '[', ']'),
        ] {
            let error = parse_error(src);
            let start = src.find(opener).unwrap();
            assert!(
                error.message.contains(&format!("Expected `{expected}`")),
                "{error:?}"
            );
            assert_eq!(error.related_labels[0].span, (start..start + 1).into());
            if src.ends_with('\n') {
                assert_eq!(error.primary_span, (src.len()..src.len()).into());
            }
        }
        let error = parse_error("42]");
        assert_eq!(error.primary_span, (2..3).into());
        assert!(error.related_labels.is_empty());
    }

    #[test]
    fn backtracking_keeps_the_missing_initializer_inside_a_body() {
        for src in [
            "let x = 1; let y = fn() { let a = ; }",
            "let x = 1; let y = (f(let a = ;))",
            "let { f = fn() 0 } let a = ;",
        ] {
            let error = parse_error(src);
            let semi = src.rfind(';').unwrap();
            assert_eq!(error.primary_span, (semi..semi + 1).into(), "{error:?}");
            assert!(error.message.contains("expression"), "{error:?}");
        }
    }

    #[test]
    fn omitted_let_tails_leave_the_enclosing_separator_unconsumed() {
        for src in [
            "let x = let y = 1;; x",
            "f(let x = 1;, let y = 2;)",
            "[let x = 1;]",
            "mod { let x = 1; }",
            "s\"{let x = 1;}\"",
        ] {
            assert!(parse_repl_item(src).is_ok(), "{src}");
        }
    }

    fn parse_repl_item(src: &str) -> Result<ReplItem<'_>, Vec<String>> {
        let toks = lex::lexer().parse(src).into_result().map_err(|errors| {
            errors
                .into_iter()
                .map(|error| error.to_string())
                .collect::<Vec<_>>()
        })?;
        let (_, item) = expr_and_item_parsers();
        item.parse(
            toks.as_slice()
                .map((src.len()..src.len()).into(), Spanned::as_parts),
        )
        .into_result()
        .map_err(|errors| errors.into_iter().map(|error| error.to_string()).collect())
    }

    #[test]
    fn test_tuple_rejects_malformed_commas() {
        for tuple in ["(,)", "(,x)", "(x,,)", "(x,,y)", "(x,y,,)"] {
            assert!(parse_repl_item(tuple).is_err(), "{tuple}");
            let case = format!("case x {{ {tuple} => x }}");
            assert!(parse_repl_item(&case).is_err(), "{case}");
        }
    }

    #[test]
    fn test_rejects_malformed_alternatives_and_aliases() {
        for src in [
            "case v { 0 | => 1 }",
            "case v { 0 | | 1 => 2 }",
            "case v { 0 or 1 => 2 }",
            "case v { 0 || 1 => 2 }",
            "case v { 0 as => 1 }",
            "case v { as name => 1 }",
            "case v { _ as 0 => 1 }",
            "case v { 0 as _ => 1 }",
            "case v { name @ 0 => 1 }",
            "case v { 0 as name | 1 => name }",
            "case v { _ => _ }",
            "let { _ = fn() 0 }",
            "let opl 2 _ = +",
        ] {
            assert!(parse_repl_item(src).is_err(), "{src}");
        }
    }

    #[test]
    fn test_reports_the_inconsistent_alternative_span() {
        let src = "case v { (_ as x) | (0 | 1 as opr 1 x) => x }";
        let tokens = lex::lexer().parse(src).unwrap();
        let (expr, _) = expr_and_item_parsers();
        let errors = expr
            .parse(
                tokens
                    .as_slice()
                    .map((src.len()..src.len()).into(), Spanned::as_parts),
            )
            .into_errors();
        assert_eq!(errors.len(), 1, "{errors:?}");
        let error = &errors[0];
        assert_eq!(
            error.to_string(),
            "Expected matching bind annotations: expected unannotated `x`, but got `opr 1 x`"
        );
        assert_eq!(&src[error.span().into_range()], "0 | 1 as opr 1 x");
    }

    #[test]
    fn test_reports_binding_count_mismatch_on_the_later_alternative() {
        let src = "case v { ((z, kept, a)) | (kept, d, c, b) => kept }";
        let tokens = lex::lexer().parse(src).unwrap();
        let (expr, _) = expr_and_item_parsers();
        let errors = expr
            .parse(
                tokens
                    .as_slice()
                    .map((src.len()..src.len()).into(), Spanned::as_parts),
            )
            .into_errors();
        assert_eq!(errors.len(), 1, "{errors:?}");
        let error = &errors[0];
        assert_eq!(error.to_string(), "Expected 3 names to bind to, but got 4");
        assert_eq!(&src[error.span().into_range()], "(kept, d, c, b)");
    }

    #[test]
    fn test_repl_item_accepts_standalone_let_with_infix_expr() {
        let expected = ReplItem::Let(LetItem {
            patt: spanned(Patt::Var("x".into())),
            init: ops(int(2), vec![("+", int(3)), ("*", int(4))]),
        });
        for source in ["let x = 2 + 3 * 4", "let x = 2 + 3 * 4;"] {
            let item = parse_repl_item(source).unwrap();
            assert!(item.spanless_eq(&expected), "{item:?}");
        }
    }

    #[test]
    fn test_repl_item_accepts_operator_declaration() {
        let item = parse_repl_item("let opr 3 sub = fn(a, b) {\n    a - b\n}").unwrap();
        let ReplItem::Let(LetItem { patt, init }) = item else {
            panic!("Expected declaration, got {item:?}");
        };
        let Patt::Var(binder) = patt.value else {
            panic!("Expected variable pattern");
        };
        assert_eq!(
            binder.fixity,
            Some(Fixity {
                assoc: OpAssoc::Right,
                precedence: 3
            })
        );
        assert_eq!(binder.name, "sub");
        assert!(matches!(init.value, SyntaxExpr::Fn(_)));
    }

    #[test]
    fn test_repl_distinguishes_recursive_declarations_from_expressions() {
        let declaration = "let { T = #(x) x; f = fn() { let x = 42; T(x) } }";
        let item = parse_repl_item(declaration).unwrap();
        let ReplItem::LetRec(bindings) = item else {
            panic!("Expected recursive let declaration, got {item:?}");
        };
        assert_eq!(bindings[0].binder.value.name, "T");
        assert!(matches!(bindings[0].init.value, SyntaxExpr::Template(_)));
        assert_eq!(bindings[1].binder.value.name, "f");
        assert!(matches!(bindings[1].init.value, SyntaxExpr::Fn(_)));
        assert!(matches!(
            parse_repl_item(&format!("{declaration};")),
            Ok(ReplItem::LetRec(_))
        ));

        let expression = format!("{declaration} f().");
        assert!(matches!(
            parse_repl_item(&expression),
            Ok(ReplItem::Expr(Spanned {
                value: SyntaxExpr::LetRec(_),
                ..
            }))
        ));
    }

    #[test]
    fn test_repl_item_accepts_ordinary_expressions_and_lets_with_bodies() {
        for (src, expected) in [
            ("42", int(42)),
            ("let x = 42;\nx", binding(None, "x", int(42), var("x"))),
        ] {
            let item = parse_repl_item(src).unwrap();
            assert!(item.spanless_eq(&ReplItem::Expr(expected)), "{item:?}");
        }
    }

    #[test]
    fn test_checked_template_desugars_to_an_alias() {
        assert_parse!(
            "#{Int()}",
            spanned(SyntaxExpr::Template(Box::new(Template {
                pattern: spanned(Patt::Alias(AliasPatt {
                    binder: spanned(IMPLICIT_TEMPLATE_HOLE.into()),
                    patt: Box::new(spanned(struct_patt("Int", vec![]))),
                })),
                params: vec![IMPLICIT_TEMPLATE_HOLE],
                constructible: true,
                guard: None,
            }))),
        );
    }

    #[test]
    fn test_checked_template_rejects_bindings() {
        for src in ["#{x}", "#{Int() as x}", "#{(1, x)}"] {
            let errors = parse_repl_item(src).unwrap_err();
            assert!(
                errors
                    .iter()
                    .any(|error| error == "A checked template pattern must not bind names"),
                "{src}: {errors:?}"
            );
        }
    }

    #[test]
    fn test_explicit_template_calls_require_grouping() {
        assert!(parse_repl_item("#(x) x(42)").is_err());
        for src in ["#(x) (x,)(42)", "#(x) x if { x > 0 }(42)"] {
            let errors = parse_repl_item(src).unwrap_err();
            assert!(
                errors.iter().any(|error| {
                    error == "Parenthesize an explicit template literal before calling it"
                }),
                "{src}: {errors:?}"
            );
        }
    }

    #[test]
    fn test_templates_require_hash() {
        assert!(parse_repl_item("@(x) x").is_err());
    }

    #[test]
    fn test_inline_template_patterns_reject_double_hash() {
        for src in ["##{Int()}", "##(x) x"] {
            assert!(parse_repl_item(src).is_err(), "{src}");
            assert!(
                parse_repl_item(&format!("case tag {{ {src} => 42 }}")).is_err(),
                "{src}"
            );
        }
    }

    #[test]
    fn test_pattern_alias_display_round_trips() {
        for (src, expected) in [
            (
                "case value { #tags.T  as tag => tag }",
                "case value { #tags.T as tag => tag }",
            ),
            (
                "case value { #{Int()}as tag => tag }",
                "case value { #{Int()} as tag => tag }",
            ),
            (
                "case value { (#(x)x) | #T => 42 }",
                "case value { (#(x) x) | #T => 42 }",
            ),
            (
                "case value { ((#(x)Int() as x) as tag) | (#T as tag) => tag }",
                "case value { ((#(x) Int() as x) as tag) | (#T as tag) => tag }",
            ),
            (
                "case value { (#T | (#(x)Int() as x)) as tag => tag }",
                "case value { (#T | #(x) Int() as x) as tag => tag }",
            ),
            (
                "case x { ((0| 1) as tag) | (_ as tag) => tag }",
                "case x { (0 | 1 as tag) | (_ as tag) => tag }",
            ),
            (
                "case x { (A() + B())as tag as whole => whole }",
                "case x { A() + B() as tag as whole => whole }",
            ),
            (
                "case x { (A() as tag) + (B() as tag) => tag }",
                "case x { (A() as tag) + (B() as tag) => tag }",
            ),
            (
                "case x { ((A() + B()) | C()) as tag => tag }",
                "case x { A() + B() | C() as tag => tag }",
            ),
            ("let [..as rest] = []", "let [.. as rest] = []"),
        ] {
            let item = parse_repl_item(src).unwrap();
            assert_eq!(item.to_string(), expected, "{src}");
            assert!(
                item.spanless_eq(&parse_repl_item(expected).unwrap()),
                "{src}"
            );
        }
    }

    #[test]
    fn test_repl_item_display() {
        for (src, expected) in [
            ("1 + 2", "(1 + 2)"),
            ("f(1).field", "f(1).field"),
            ("let t = (1, (2,),)", "let t = (1, (2,))"),
            ("let t = #(x)Pair(x, 2)", "let t = #(x) Pair(x, 2)"),
            ("#{ (1, ..) | (2, ..) }", "#{(1, ..) | (2, ..)}"),
            ("case t { (x,) => (x,) }", "case t { (x,) => (x,) }"),
            ("case x { 0 => 1,_ => 2, }", "case x { 0 => 1, _ => 2 }"),
            ("let  x = 42", "let x = 42"),
            (
                "let opr 3 sub = fn(a,b){a - b}",
                "let opr 3 sub = fn(a, b) {(a - b)}",
            ),
            (
                "let {f = fn(){42}; opl 2 g = fn(x){x}}",
                "let { f = fn() { 42 }; opl 2 g = fn(x) { x }; }",
            ),
            (
                "let {T = #(x)Pair(x,2); Pair = fn(a,b){a}}",
                "let { T = #(x) Pair(x, 2); Pair = fn(a, b) { a }; }",
            ),
        ] {
            assert_eq!(parse_repl_item(src).unwrap().to_string(), expected, "{src}");
        }
    }

    #[test]
    fn test_repl_item_spanless_eq_preserves_structure() {
        let src = "let { f = fn(x) x; opl 2 g = fn() f(42) }";
        let shifted = format!("  {src}");
        let item = parse_repl_item(src).unwrap();
        assert!(item.spanless_eq(&parse_repl_item(&shifted).unwrap()));

        for different in [
            "let { f = fn(x) x; opr 2 g = fn() f(42) }",
            "let { f = fn(x) x; opl 2 g = fn() f(43) }",
            "let { opl 2 g = fn() f(42); f = fn(x) x }",
            "let { f = fn(x) x; opl 2 g = fn() f(42) } g.",
        ] {
            assert!(
                !item.spanless_eq(&parse_repl_item(different).unwrap()),
                "{different}"
            );
        }
    }

    #[test]
    fn test_standalone_let_is_only_valid_at_the_repl_root() {
        let src = "let x = 42";
        assert!(matches!(parse_repl_item(src), Ok(ReplItem::Let(_))));
        let toks = lex::lexer().parse(src).unwrap();
        let (expr, _) = expr_and_item_parsers();
        assert!(
            expr.parse(
                toks.as_slice()
                    .map((src.len()..src.len()).into(), Spanned::as_parts)
            )
            .has_errors()
        );

        for src in ["let x =", "{ let x = 42 }", "let x = 42 }"] {
            assert!(parse_repl_item(src).is_err(), "{src}");
        }
    }
}
