use chumsky::prelude::*;

use super::declare::*;

pub fn lexer<'src>()
-> impl Parser<'src, &'src str, Vec<Spanned<Token<'src>>>, extra::Err<Rich<'src, char, Span>>> {
    let float = {
        let digits = text::digits(10).to_slice();

        let frac = just('.').then(digits);

        let exp = just('e')
            .or(just('E'))
            .then(one_of("+-").or_not())
            .then(digits);

        just('-')
            .or_not()
            .then(text::int(10))
            .then(frac.or_not())
            .then(exp.or_not())
            .filter(|(((_sign, _int), frac), exp)| frac.is_some() || exp.is_some())
            .to_slice()
            .from_str()
            .unwrapped()
            .map(Token::Float)
    };

    let ident_char = any().filter(|c: &char| {
        !c.is_whitespace()
            && !matches!(
                c,
                '(' | ')' | '{' | '}' | '[' | ']' | ',' | ';' | '.' | '#' | '"'
            )
    });

    let prefixed = just('-')
        .or_not()
        .then(choice((
            just("0b").to(2),
            just("0o").to(8),
            just("0x").to(16),
        )))
        // Keep invalid digits in the literal so the radix check reports the full span.
        .then(
            any()
                .filter(|c: &char| *c != 'u' && (c.is_ascii_alphanumeric() || *c == '_'))
                .repeated()
                .to_slice(),
        )
        .map(|((sign, radix), digits)| (sign, radix, digits));

    let decimal = just('-')
        .or_not()
        .then(text::int(10))
        .to_slice()
        .map(|digits| (None, 10, digits));

    let int = prefixed
        .or(decimal)
        .then(
            just('u')
                .then_ignore(choice((
                    just("//").rewind().ignored(),
                    ident_char.not().ignored(),
                )))
                .or_not(),
        )
        .map(|((sign, radix, digits), suffix)| {
            let signed;
            let digits = if sign.is_some() {
                signed = format!("-{digits}");
                signed.as_str()
            } else {
                digits
            };
            if suffix.is_some() {
                u64::from_str_radix(digits, radix)
                    .map(Token::Uint)
                    .map_err(|err| format!("Invalid unsigned integer literal: {err}"))
            } else {
                i64::from_str_radix(digits, radix)
                    .map(Token::Int)
                    .map_err(|err| format!("Invalid integer literal: {err}"))
            }
        });

    let escape = just('\\').ignore_then(choice((
        just('\'').to('\''),
        just('"').to('"'),
        just('\\').to('\\'),
        just('n').to('\n'),
        just('r').to('\r'),
        just('t').to('\t'),
        just('0').to('\0'),
    )));

    let character = any()
        .filter(|c: &char| !matches!(c, '\'' | '\\' | '\n' | '\r'))
        .or(escape)
        .delimited_by(just('\''), just('\''))
        .map(Token::Char)
        .labelled("character literal");

    let string = none_of("\"\\")
        .or(escape)
        .repeated()
        .collect::<String>()
        .delimited_by(just('"'), just('"'))
        .map(|text| Token::Str(text.into()))
        .labelled("string literal");

    let ctrl = choice((
        just('(').to(Token::OpenParen),
        just(')').to(Token::CloseParen),
        just('{').to(Token::OpenBrace),
        just('}').to(Token::CloseBrace),
        just('[').to(Token::OpenBracket),
        just(']').to(Token::CloseBracket),
        just(',').to(Token::Comma),
        just(';').to(Token::Semicolon),
        just('.').to(Token::Dot),
        just('#').to(Token::Hash),
    ));

    let ident = ident_char
        .filter(|c| *c != '\'')
        .then(ident_char.repeated())
        .to_slice()
        .map(|s| match s {
            "fn" => Token::Fn,
            "as" => Token::As,
            "let" => Token::Let,
            "case" => Token::Case,
            "opl" => Token::Opl,
            "opr" => Token::Opr,
            "unit" => Token::Unit,
            "true" => Token::Bool(true),
            "false" => Token::Bool(false),
            "if" => Token::If,
            "else" => Token::Else,
            "import" => Token::Import,
            "<-" => Token::BindArrow,
            "=" => Token::Assign,
            "_" => Token::Wildcard,
            _ => Token::Ident(s),
        });

    let tok = choice((
        float.map(Ok),
        int,
        character.map(Ok),
        string.map(Ok),
        ctrl.map(Ok),
        ident.map(Ok),
    ));

    let comment = just("//")
        .then(any().and_is(just('\n').not()).repeated())
        .padded();

    let trivia = comment.repeated().padded();
    let token = tok
        .map_with(|tok, e| Spanned::new(tok, e.span()))
        .recover_with(skip_then_retry_until(any().ignored(), end()));
    let part = choice((
        just("{{").to('{'),
        just("}}").to('}'),
        escape,
        none_of("\"\\{}"),
    ))
    .repeated()
    .collect::<String>()
    .then(one_of("\"{"))
    .map(|(text, end)| match end {
        '{' => Token::InterpPart(text.into()),
        _ => Token::InterpEnd(text.into()),
    })
    .labelled("interpolated string");
    let spec = just(',')
        .ignore_then(none_of('}').repeated().to_slice())
        .or_not()
        .then_ignore(just('}'))
        .map(|s: Option<&str>| Token::InterpSpec(s.unwrap_or_default().trim()));

    custom(move |input| {
        let mut tokens = Vec::new();
        // Each open interpolation tracks its own delimiter depth. Inside a
        // call, tuple, array or block, commas and braces are ordinary tokens.
        let mut holes = Vec::new();
        loop {
            input.parse(&trivia)?;
            let start = input.cursor();
            if matches!(holes.last(), Some(0)) && matches!(input.peek(), Some(',' | '}')) {
                let spec = input.parse(&spec)?;
                tokens.push(Spanned::new(Ok(spec), input.span_since(&start)));
                holes.pop();
            } else {
                if input.peek().is_none() {
                    if !holes.is_empty() {
                        return Err(Rich::custom(
                            input.span_since(&start),
                            "Unclosed interpolation",
                        ));
                    }
                    break;
                }
                let Spanned { value, span } = input.parse(&token)?;
                if let (Some(depth), Ok(tok)) = (holes.last_mut(), &value) {
                    match tok {
                        Token::OpenParen | Token::OpenBracket | Token::OpenBrace => *depth += 1,
                        Token::CloseParen | Token::CloseBracket | Token::CloseBrace
                            if *depth > 0 =>
                        {
                            *depth -= 1
                        }
                        _ => {}
                    }
                }
                let prefix = matches!(value, Ok(Token::Ident(_))) && input.peek() == Some('"');
                tokens.push(Spanned::new(value, span));
                if !prefix {
                    continue;
                }
                input.next();
            }

            let start = input.cursor();
            let text = input.parse(&part)?;
            if matches!(text, Token::InterpPart(_)) {
                holes.push(0);
            }
            tokens.push(Spanned::new(Ok(text), input.span_since(&start)));
        }
        Ok(tokens)
    })
    // Validate after tokenization so invalid integers cannot fall back to identifiers
    // or recover into executable fragments of the original literal.
    .try_map(|toks, _| {
        toks.into_iter()
            .map(|Spanned { value, span }| {
                value
                    .map(|tok| Spanned::new(tok, span))
                    .map_err(|err| Rich::custom(span, err))
            })
            .collect()
    })
}

#[cfg(test)]
mod tests {
    use ariadne::{Color, Label, Report, ReportKind, sources};

    use super::*;

    macro_rules! assert_lex {
        ($src:literal, $($expected:expr),* $(,)?) => {
            let src = $src;
            let expected = vec![$($expected,)*];

            let (toks, errs) = lexer().parse(src).into_output_errors();

            errs.into_iter()
                .map(|e| e.map_token(|tok| tok.to_string()))
                .for_each(|e| {
                    Report::build(ReportKind::Error, ("src", e.span().into_range()))
                        .with_config(ariadne::Config::new().with_index_type(ariadne::IndexType::Byte))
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

            assert_eq!(
                toks.unwrap()
                    .into_iter()
                    .map(|tok| tok.value)
                    .collect::<Vec<_>>(),
                expected,
            );
        }
    }

    #[test]
    fn test_float() {
        assert_lex!(
            "3.14 -2.718 1.0e10 3e8 -1.0E-5",
            Token::Float(3.14),
            Token::Float(-2.718),
            Token::Float(1.0e10),
            Token::Float(3e8),
            Token::Float(-1.0e-5),
        );
    }

    #[test]
    fn test_int() {
        assert_lex!(
            "123 -456 7890",
            Token::Int(123),
            Token::Int(-456),
            Token::Int(7890),
        );
    }

    #[test]
    fn test_int_boundaries() {
        assert_lex!(
            "9223372036854775807 -9223372036854775808 0 -0",
            Token::Int(i64::MAX),
            Token::Int(i64::MIN),
            Token::Int(0),
            Token::Int(0),
        );
    }

    #[test]
    fn test_uint_literals() {
        assert_lex!(
            "0u 18446744073709551615u// comment\n42u 1unit",
            Token::Uint(0),
            Token::Uint(u64::MAX),
            Token::Uint(42),
            Token::Int(1),
            Token::Unit,
        );
    }

    #[test]
    fn test_prefixed_integers() {
        assert_lex!(
            "0b001010 -0o12 0xDeAd 0b1010u 0o12u 0xffffffffffffffffu// comment\n-0x8000000000000000",
            Token::Int(10),
            Token::Int(-10),
            Token::Int(0xdead),
            Token::Uint(10),
            Token::Uint(10),
            Token::Uint(u64::MAX),
            Token::Int(i64::MIN),
        );
    }

    #[test]
    fn test_invalid_uint_literals() {
        for literal in [
            "-1u",
            "-0u",
            "18446744073709551616u",
            "-0b1u",
            "0o8u",
            "0xu",
            "0x10000000000000000u",
        ] {
            let src = format!("f({literal}).");
            let (toks, errs) = lexer().parse(&src).into_output_errors();
            assert!(toks.is_none(), "{src}");
            assert_eq!(errs.len(), 1, "{src}: {errs:?}");
            assert_eq!(errs[0].span().into_range(), 2..2 + literal.len(), "{src}");
            assert!(
                errs[0]
                    .to_string()
                    .contains("Invalid unsigned integer literal"),
                "{src}: {errs:?}",
            );
        }
    }

    #[test]
    fn test_char_literals() {
        assert_lex!(
            r#"'a' '🦀' ' ' '\'' '\\' '\n' '\r' '\t' '\0' foo'"#,
            Token::Char('a'),
            Token::Char('🦀'),
            Token::Char(' '),
            Token::Char('\''),
            Token::Char('\\'),
            Token::Char('\n'),
            Token::Char('\r'),
            Token::Char('\t'),
            Token::Char('\0'),
            Token::Ident("foo'"),
        );
    }

    #[test]
    fn test_invalid_char_literals() {
        for literal in ["''", "'ab'", "'a", r"'\q'", "'\n'"] {
            assert!(lexer().parse(literal).has_errors(), "{literal:?}");
        }
    }

    #[test]
    fn test_keywords_match_complete_eel_identifiers() {
        assert_lex!(
            "fn as let case opl opr unit fn+ aside as+ let? case! opl* opr- unit'",
            Token::Fn,
            Token::As,
            Token::Let,
            Token::Case,
            Token::Opl,
            Token::Opr,
            Token::Unit,
            Token::Ident("fn+"),
            Token::Ident("aside"),
            Token::Ident("as+"),
            Token::Ident("let?"),
            Token::Ident("case!"),
            Token::Ident("opl*"),
            Token::Ident("opr-"),
            Token::Ident("unit'"),
        );
    }

    #[test]
    fn test_semicolon_delimits_identifiers_and_literals() {
        assert_lex!(
            r#"name;42u;unit;';';";""#,
            Token::Ident("name"),
            Token::Semicolon,
            Token::Uint(42),
            Token::Semicolon,
            Token::Unit,
            Token::Semicolon,
            Token::Char(';'),
            Token::Semicolon,
            Token::Str(";".to_owned().into()),
        );
    }

    #[test]
    fn test_if_keywords() {
        assert_lex!(
            "if else iffy elsewhere if+ else?",
            Token::If,
            Token::Else,
            Token::Ident("iffy"),
            Token::Ident("elsewhere"),
            Token::Ident("if+"),
            Token::Ident("else?"),
        );
    }

    #[test]
    fn test_bool_literals() {
        assert_lex!(
            "true false trueish false_value true+",
            Token::Bool(true),
            Token::Bool(false),
            Token::Ident("trueish"),
            Token::Ident("false_value"),
            Token::Ident("true+"),
        );
    }

    #[test]
    fn test_logical_operator_tokens() {
        assert_lex!(
            "true || false && true | false != true",
            Token::Bool(true),
            Token::Ident("||"),
            Token::Bool(false),
            Token::Ident("&&"),
            Token::Bool(true),
            Token::Ident("|"),
            Token::Bool(false),
            Token::Ident("!="),
            Token::Bool(true),
        );
    }

    #[test]
    fn test_or_and_pipe_are_identifiers() {
        assert_lex!(
            "or order or_else or+ and | || |= a|b",
            Token::Ident("or"),
            Token::Ident("order"),
            Token::Ident("or_else"),
            Token::Ident("or+"),
            Token::Ident("and"),
            Token::Ident("|"),
            Token::Ident("||"),
            Token::Ident("|="),
            Token::Ident("a|b"),
        );
    }

    #[test]
    fn test_invalid_int_literals() {
        for literal in [
            "0b",
            "0b102",
            "0o78",
            "0xfg",
            "0x8000000000000000",
            "-0x8000000000000001",
            "9223372036854775808",
            "-9223372036854775809",
            "18446744073709551615",
            "99999999999999999999999999999999999999999999999999",
            "-99999999999999999999999999999999999999999999999999",
        ] {
            for (prefix, suffix) in [("", ""), ("print(", ")."), ("let x = ", " 42")] {
                let src = format!("{prefix}{literal}{suffix}");
                let (toks, errs) = lexer().parse(&src).into_output_errors();

                assert!(toks.is_none(), "Invalid integer produced tokens: {src}");
                assert_eq!(errs.len(), 1, "{src}: {errs:?}");
                assert_eq!(
                    errs[0].span().into_range(),
                    prefix.len()..prefix.len() + literal.len(),
                    "{src}",
                );
                assert!(
                    errs[0]
                        .reason()
                        .to_string()
                        .contains("Invalid integer literal"),
                    "{src}: {:?}",
                    errs[0],
                );
            }
        }
    }

    #[test]
    fn test_large_float_literals_remain_valid() {
        assert_lex!(
            "9223372036854775808.0 -9223372036854775809.0 1e999",
            Token::Float(9223372036854775808.0),
            Token::Float(-9223372036854775809.0),
            Token::Float(f64::INFINITY),
        );
    }

    #[test]
    fn interpolation_requires_an_adjacent_prefix_and_balanced_braces() {
        assert_lex!(
            r#"$ "{x}" tag"{{\n}}""#,
            Token::Ident("$"),
            Token::Str("{x}".to_owned().into()),
            Token::Ident("tag"),
            Token::InterpEnd("{\n}".to_owned().into()),
        );
        for src in [r#"$"}""#, r#"$"{x""#, r#"$"{x, #x""#, r#"tag"{{"#] {
            assert!(lexer().parse(src).has_errors(), "{src}");
        }
    }

    #[test]
    fn test_ident() {
        assert_lex!(
            r#"foo bar _baz abc123 🦀 ::<> a+b @ @T a@b foo"bar"foo"#,
            Token::Ident("foo"),
            Token::Ident("bar"),
            Token::Ident("_baz"),
            Token::Ident("abc123"),
            Token::Ident("🦀"),
            Token::Ident("::<>"),
            Token::Ident("a+b"),
            Token::Ident("@"),
            Token::Ident("@T"),
            Token::Ident("a@b"),
            Token::Ident("foo"),
            Token::InterpEnd(String::from("bar").into()),
            Token::Ident("foo"),
        );
    }

    #[test]
    fn test_import_keyword() {
        assert_lex!(
            "import my_dir.my_mod import+ mod",
            Token::Import,
            Token::Ident("my_dir"),
            Token::Dot,
            Token::Ident("my_mod"),
            Token::Ident("import+"),
            Token::Ident("mod"),
        );
    }

    #[test]
    fn test_pattern_alias_tokens() {
        assert_lex!(
            "Some(_)as whole |(_name,)",
            Token::Ident("Some"),
            Token::OpenParen,
            Token::Wildcard,
            Token::CloseParen,
            Token::As,
            Token::Ident("whole"),
            Token::Ident("|"),
            Token::OpenParen,
            Token::Ident("_name"),
            Token::Comma,
            Token::CloseParen,
        );
    }

    #[test]
    fn test_template_tokens_without_spaces() {
        assert_lex!(
            "#tags.T as tag #{Int()}",
            Token::Hash,
            Token::Ident("tags"),
            Token::Dot,
            Token::Ident("T"),
            Token::As,
            Token::Ident("tag"),
            Token::Hash,
            Token::OpenBrace,
            Token::Ident("Int"),
            Token::OpenParen,
            Token::CloseParen,
            Token::CloseBrace,
        );
    }
}
