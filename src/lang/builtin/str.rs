use std::rc::Rc;

use super::{count_arg, flag, index_arg, intrinsic, tuple, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DATA: &str = "__str_data";
const NON_CHAR_ITEM: &str = "Expected a char from the iterator";

pub mod literal {
    use super::*;

    // Must contain space to avoid colliding with user-defined names.
    pub const CTOR: &str = "string literal constructor";

    pub fn create<'src>(
        text: Rc<String>,
        env: &Env<'src>,
        span: Span,
    ) -> Result<Value<'src>, Diagnostic> {
        let ctor = interp::lookup_binding(env, CTOR, span)?;
        let Some(Value::Definition(Definition::Function(ctor))) = ctor.as_deref() else {
            // Core bundled scopes (such as std.opt) load before std.str.
            // Preserve literal text there for diagnostics without importing Str.
            return Ok(Value::Native(NativeValue::Str(text)));
        };

        let mut applied = interp::apply_nullary_closure(ctor, span)?;
        set_backing(&mut applied, text);
        Ok(Value::Struct(applied))
    }
}

fn backing<'a>(value: Option<&'a ValueRef<'_>>) -> Option<&'a str> {
    match value.map(ValueRef::as_ref) {
        Some(Value::Native(NativeValue::Str(text))) => Some(text.as_str()),
        _ => None,
    }
}

fn require_backing<'a>(value: Option<&'a ValueRef<'_>>, span: Span) -> Result<&'a str, Diagnostic> {
    backing(value).ok_or_else(|| Diagnostic::new(span, "Expected native Str backing"))
}

pub fn contents<'a>(applied: &'a Struct<'_>) -> Option<&'a str> {
    let text = backing(applied.applied_env.get(DATA))?;
    let Some(Value::Definition(Definition::Function(ctor))) =
        applied.applied_env.get("Str").map(ValueRef::as_ref)
    else {
        return None;
    };
    (applied.ctor == ctor.definition().id).then_some(text)
}

pub fn require_str<'a>(value: &'a Value<'_>, span: Span) -> Result<&'a str, Diagnostic> {
    match value {
        Value::Struct(value) => contents(value),
        _ => None,
    }
    .ok_or_else(|| Diagnostic::new(span, "Expected a Str"))
}

fn native<'src>(text: Rc<String>) -> ValueRef<'src> {
    ValueRef::new(Value::Native(NativeValue::Str(text)))
}

fn set_backing(applied: &mut Struct<'_>, text: Rc<String>) {
    applied.applied_env.insert_mut(DATA, native(text));
}

fn char_value<'src>(c: char) -> ValueRef<'src> {
    ValueRef::new(Value::Prim(Prim::Char(c)))
}

fn pattern<'a>(
    value: &'a Value<'_>,
    buf: &'a mut [u8; 4],
    span: Span,
) -> Result<&'a str, Diagnostic> {
    match value {
        Value::Prim(Prim::Char(c)) => Some(&*c.encode_utf8(buf)),
        Value::Struct(s) => contents(s),
        _ => None,
    }
    .ok_or_else(|| Diagnostic::new(span, "Expected a Char or Str"))
}

fn search<'src>(
    env: &Env<'src>,
    span: Span,
    matches: impl FnOnce(&str, &str) -> bool,
) -> Result<Value<'src>, Diagnostic> {
    let text = require_backing(env.get("data"), span)?;
    let mut buf = [0; 4];
    let needle = pattern(&env["needle"], &mut buf, span)?;
    Ok(Value::Prim(Prim::Bool(matches(text, needle))))
}

fn replace<'src>(
    env: &Env<'src>,
    span: Span,
    apply: impl FnOnce(&str, &str, &str) -> String,
) -> Result<Value<'src>, Diagnostic> {
    let text = require_backing(env.get("data"), span)?;
    let mut from_buf = [0; 4];
    let mut to_buf = [0; 4];
    let (from, to) = match (env["from"].as_ref(), env["to"].as_ref()) {
        (Value::Prim(Prim::Char(from)), Value::Prim(Prim::Char(to))) => (
            &*from.encode_utf8(&mut from_buf),
            &*to.encode_utf8(&mut to_buf),
        ),
        (from @ Value::Struct(_), to @ Value::Struct(_)) => {
            (require_str(from, span)?, require_str(to, span)?)
        }
        _ => return Err(Diagnostic::new(span, "Expected two Chars or two Strs")),
    };

    with_backing(Some(&env["template"]), apply(text, from, to), span)
}

fn text_step<'src>(
    part: &str,
    next: usize,
    env: &Env<'src>,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    let part = with_backing(Some(&env["template"]), part.to_owned(), span)?;
    let offset = ValueRef::new(Value::Prim(Prim::Uint(next as u64)));
    let pair = tuple::literal::create(Rc::new([ValueRef::new(part), offset]), env, span)?;
    wrap_option(Some(ValueRef::new(pair)), env, span)
}

fn remaining_text<'a>(env: &'a Env<'_>, span: Span) -> Result<&'a str, Diagnostic> {
    let text = require_backing(env.get("data"), span)?;
    let count = count_arg(env, span)?;
    index_arg(env, span)?
        .and_then(|start| text.get(start..)?.get(..count))
        .ok_or_else(|| Diagnostic::new(span, "Invalid string iterator bounds"))
}

fn last_separator(text: &str, separator: &str) -> Option<usize> {
    let last = text.rfind(separator)?;
    // A rightmost match can overlap an earlier, left-aligned match.
    // Only then do we need to replay the forward search.
    let overlaps = text[..last]
        .char_indices()
        .rev()
        .take_while(|(i, _)| last - i < separator.len())
        .any(|(i, _)| text[i..].starts_with(separator));
    if overlaps {
        text.match_indices(separator).last().map(|(i, _)| i)
    } else {
        Some(last)
    }
}

fn split_next<'src>(env: &Env<'src>, span: Span) -> Result<Value<'src>, Diagnostic> {
    let rest = remaining_text(env, span)?;
    let back = flag(env, "back");
    let (part, consumed) = match env["separator"].as_ref() {
        Value::Prim(Prim::Unit) => {
            let mut words = rest.split_whitespace();
            let Some(word) = (if back {
                words.next_back()
            } else {
                words.next()
            }) else {
                return wrap_option(None, env, span);
            };
            let trimmed = if back {
                rest.trim_end()
            } else {
                rest.trim_start()
            };
            (word, rest.len() - trimmed.len() + word.len())
        }
        separator => {
            let mut buf = [0; 4];
            let separator = pattern(separator, &mut buf, span)?;
            if separator.is_empty() {
                return Err(Diagnostic::new(span, "Expected a nonempty separator"));
            }

            // Consuming one extra byte marks the final field, even if empty.
            let at = if back {
                last_separator(rest, separator)
            } else {
                rest.find(separator)
            };
            match at {
                Some(i) if back => (&rest[i + separator.len()..], rest.len() - i),
                Some(i) => (&rest[..i], i + separator.len()),
                None => (rest, rest.len() + 1),
            }
        }
    };

    text_step(part, consumed, env, span)
}

fn line_next<'src>(env: &Env<'src>, span: Span) -> Result<Value<'src>, Diagnostic> {
    let rest = remaining_text(env, span)?;
    if rest.is_empty() {
        return wrap_option(None, env, span);
    }
    let raw = if flag(env, "back") {
        let body = rest.strip_suffix('\n').unwrap_or(rest);
        &rest[body.rfind('\n').map_or(0, |i| i + 1)..]
    } else {
        &rest[..rest.find('\n').map_or(rest.len(), |i| i + 1)]
    };
    let line = raw
        .strip_suffix("\r\n")
        .or_else(|| raw.strip_suffix('\n'))
        .unwrap_or(raw);
    text_step(line, raw.len(), env, span)
}

// The bundled wrapper supplies a fresh Str() so the result has the same
// constructor and fields. Its captured backing is not an argument or a field.
pub fn with_backing<'src>(
    template: Option<&Value<'src>>,
    text: String,
    span: Span,
) -> Result<Value<'src>, Diagnostic> {
    let Some(Value::Struct(template)) = template else {
        return Err(Diagnostic::new(span, "Expected a Str template"));
    };

    require_backing(template.applied_env.get(DATA), span)?;

    let mut result = template.clone();
    set_backing(&mut result, Rc::new(text));

    Ok(Value::Struct(result))
}

// The Eel wrapper unwraps Option into either a pair or unit.
fn collect_text(
    env: &Env<'_>,
    separator: Option<&str>,
    span: Span,
) -> Result<Option<String>, Diagnostic> {
    let mut text = String::new();
    let mut first = true;
    let mut cursor = env["cursor"].clone();
    let advance = &env["advance"];

    loop {
        let next = interp::eval_unary_function(advance, cursor, span)?;
        let pair = match &next {
            Value::Prim(Prim::Unit) => return Ok(Some(text)),
            Value::Struct(pair) => tuple::contents(pair),
            _ => None,
        };
        let Some([item, rest]) = pair else {
            return Err(Diagnostic::new(span, "Expected an iterator step"));
        };

        match (separator, item.as_ref()) {
            (None, Value::Prim(Prim::Char(c))) => text.push(*c),
            (Some(separator), Value::Struct(value)) if let Some(part) = contents(value) => {
                if !first {
                    text.push_str(separator);
                }
                text.push_str(part);
                first = false;
            }
            _ => return Ok(None),
        }

        cursor = rest.clone();
    }
}

/// Adds private intrinsics to the scope of the bundled std.str module only.
pub fn install(env: &mut Env<'_>) {
    super::iter::install_source(env);
    env.insert_mut(DATA, native(Rc::default()));
    macro_rules! transform {
        ($name:literal, $apply:expr) => {
            env.insert_mut(
                $name,
                intrinsic(
                    $name,
                    Env::new(),
                    &["data", "template"],
                    Expr::Builtin(|expr, env| {
                        let text = require_backing(env.get("data"), expr.span)?;
                        with_backing(Some(&env["template"]), $apply(text), expr.span)
                    }),
                ),
            );
        };
    }
    transform!("__str_lower", str::to_lowercase);
    transform!("__str_upper", str::to_uppercase);
    transform!("__str_ascii_lower", str::to_ascii_lowercase);
    transform!("__str_ascii_upper", str::to_ascii_uppercase);
    transform!("__str_reverse", |s: &str| s.chars().rev().collect());
    env.insert_mut(
        "__str_ascii",
        intrinsic(
            "__str_ascii",
            Env::new(),
            &["data"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                Ok(Value::Prim(Prim::Bool(text.is_ascii())))
            }),
        ),
    );
    env.insert_mut(
        "__str_find",
        intrinsic(
            "__str_find",
            Env::new(),
            &["data", "needle", "reverse", "some", "none"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let mut buf = [0; 4];
                let needle = pattern(&env["needle"], &mut buf, expr.span)?;
                let found = if flag(env, "reverse") {
                    text.rfind(needle)
                } else {
                    text.find(needle)
                };
                let index = found.map(|i| {
                    ValueRef::new(Value::Prim(Prim::Uint(text[..i].chars().count() as u64)))
                });
                wrap_option(index, env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_byte",
        intrinsic(
            "__str_byte",
            Env::new(),
            &["data", "index", "some", "none"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let byte = index_arg(env, expr.span)?
                    .and_then(|i| text.as_bytes().get(i))
                    .map(|b| ValueRef::new(Value::Prim(Prim::Uint(u64::from(*b)))));
                wrap_option(byte, env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_format",
        intrinsic(
            "__str_format",
            Env::new(),
            &[
                "data",
                "style",
                "fill",
                "align",
                "width",
                "precision",
                "template",
            ],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let formatted = super::fmt::display_text(text, env, expr.span)?;
                with_backing(Some(&env["template"]), formatted, expr.span)
            }),
        ),
    );

    // Lexicographic order of valid UTF-8 also orders Unicode scalar values.
    env.insert_mut(
        "__str_cmp",
        intrinsic(
            "__str_cmp",
            Env::new(),
            &["data", "other", "less", "equal", "greater"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let other = require_str(&env["other"], expr.span)?;
                super::wrap_ordering(text.cmp(other), env, expr.span)
            }),
        ),
    );

    env.insert_mut(
        "__str_len",
        intrinsic(
            "__str_len",
            Env::new(),
            &["data", "bytes"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let len = if flag(env, "bytes") {
                    text.len()
                } else {
                    text.chars().count()
                };
                Ok(Value::Prim(Prim::Uint(len as u64)))
            }),
        ),
    );
    env.insert_mut(
        "__str_is_empty",
        intrinsic(
            "__str_is_empty",
            Env::new(),
            &["data"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                Ok(Value::Prim(Prim::Bool(text.is_empty())))
            }),
        ),
    );

    for (name, body) in [
        (
            "__str_contains",
            Expr::Builtin(|expr, env| search(env, expr.span, |text, needle| text.contains(needle))),
        ),
        (
            "__str_starts_with",
            Expr::Builtin(|expr, env| {
                search(env, expr.span, |text, needle| text.starts_with(needle))
            }),
        ),
        (
            "__str_ends_with",
            Expr::Builtin(|expr, env| {
                search(env, expr.span, |text, needle| text.ends_with(needle))
            }),
        ),
    ] {
        env.insert_mut(name, intrinsic(name, Env::new(), &["data", "needle"], body));
    }

    env.insert_mut(
        "__str_trim",
        intrinsic(
            "__str_trim",
            Env::new(),
            &["data", "pat", "start", "end", "template"],
            Expr::Builtin(|expr, env| {
                let mut text = require_backing(env.get("data"), expr.span)?;
                let mut buf = [0; 4];
                let pat = match env["pat"].as_ref() {
                    Value::Prim(Prim::Unit) => None,
                    value => Some(pattern(value, &mut buf, expr.span)?),
                };

                if flag(env, "start") {
                    text = match pat {
                        Some(pat) => text.trim_start_matches(pat),
                        None => text.trim_start(),
                    };
                }
                if flag(env, "end") {
                    text = match pat {
                        Some(pat) => text.trim_end_matches(pat),
                        None => text.trim_end(),
                    };
                }

                with_backing(Some(&env["template"]), text.to_owned(), expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_strip",
        intrinsic(
            "__str_strip",
            Env::new(),
            &["data", "pat", "start", "template"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let mut buf = [0; 4];
                let pat = pattern(&env["pat"], &mut buf, expr.span)?;
                let stripped = if flag(env, "start") {
                    text.strip_prefix(pat)
                } else {
                    text.strip_suffix(pat)
                };
                with_backing(
                    Some(&env["template"]),
                    stripped.unwrap_or(text).to_owned(),
                    expr.span,
                )
            }),
        ),
    );

    for (name, body) in [
        (
            "__str_replace",
            Expr::Builtin(|expr, env| replace(env, expr.span, |s, from, to| s.replace(from, to))),
        ),
        (
            "__str_replace_first",
            Expr::Builtin(|expr, env| {
                replace(env, expr.span, |s, from, to| s.replacen(from, to, 1))
            }),
        ),
        (
            "__str_replace_last",
            Expr::Builtin(|expr, env| {
                replace(env, expr.span, |s, from, to| match s.rsplit_once(from) {
                    Some((left, right)) => [left, to, right].concat(),
                    None => s.to_owned(),
                })
            }),
        ),
    ] {
        env.insert_mut(
            name,
            intrinsic(name, Env::new(), &["data", "from", "to", "template"], body),
        );
    }

    env.insert_mut(
        "__str_concat",
        intrinsic(
            "__str_concat",
            Env::new(),
            &["data", "other", "template"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let other = require_str(&env["other"], expr.span)?;
                with_backing(
                    env.get("template").map(ValueRef::as_ref),
                    [text, other].concat(),
                    expr.span,
                )
            }),
        ),
    );
    env.insert_mut(
        "__str_repeat",
        intrinsic(
            "__str_repeat",
            Env::new(),
            &["data", "count", "template"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let count = count_arg(env, expr.span)?;
                let mut repeated = String::new();
                if !text.is_empty() {
                    let too_large = || Diagnostic::new(expr.span, "Repeated string is too large");
                    let len = text.len().checked_mul(count).ok_or_else(too_large)?;
                    repeated.try_reserve_exact(len).map_err(|_| too_large())?;
                    for _ in 0..count {
                        repeated.push_str(text);
                    }
                }

                with_backing(
                    env.get("template").map(ValueRef::as_ref),
                    repeated,
                    expr.span,
                )
            }),
        ),
    );
    env.insert_mut(
        "__str_push",
        intrinsic(
            "__str_push",
            Env::new(),
            &["data", "c", "front", "template"],
            Expr::Builtin(|expr, env| {
                let Some(Value::Prim(Prim::Char(c))) = env.get("c").map(ValueRef::as_ref) else {
                    return Err(Diagnostic::new(expr.span, "Expected a char to insert"));
                };
                let text = require_backing(env.get("data"), expr.span)?;
                let mut updated = String::with_capacity(text.len() + c.len_utf8());
                if flag(env, "front") {
                    updated.push(*c);
                    updated.push_str(text);
                } else {
                    updated.push_str(text);
                    updated.push(*c);
                }

                with_backing(
                    env.get("template").map(ValueRef::as_ref),
                    updated,
                    expr.span,
                )
            }),
        ),
    );

    env.insert_mut(
        "__str_split",
        intrinsic(
            "__str_split",
            tuple::literal::scope(env),
            &["data", "front", "template", "some", "none"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let front = flag(env, "front");
                let edge = if front {
                    text.chars().next()
                } else {
                    text.chars().next_back()
                };
                let Some(edge) = edge else {
                    return wrap_option(None, env, expr.span);
                };

                let rest = if front {
                    &text[edge.len_utf8()..]
                } else {
                    &text[..text.len() - edge.len_utf8()]
                };
                let rest = ValueRef::new(with_backing(
                    env.get("template").map(ValueRef::as_ref),
                    rest.to_owned(),
                    expr.span,
                )?);

                let edge = char_value(edge);
                let pair = if front { [edge, rest] } else { [rest, edge] };
                let pair = tuple::literal::create(Rc::new(pair), env, expr.span)?;
                wrap_option(Some(ValueRef::new(pair)), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_get",
        intrinsic(
            "__str_get",
            Env::new(),
            &["data", "index", "some", "none"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let index = index_arg(env, expr.span)?;
                let c = index.and_then(|n| text.chars().nth(n));
                wrap_option(c.map(char_value), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_last",
        intrinsic(
            "__str_last",
            Env::new(),
            &["data", "some", "none"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                wrap_option(text.chars().next_back().map(char_value), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_slice",
        intrinsic(
            "__str_slice",
            Env::new(),
            &["data", "count", "prefix", "template"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                let count = count_arg(env, expr.span)?;
                let offset = text
                    .char_indices()
                    .nth(count)
                    .map_or(text.len(), |(i, _)| i);
                let (prefix, suffix) = text.split_at(offset);
                let slice = if flag(env, "prefix") { prefix } else { suffix };
                with_backing(
                    env.get("template").map(ValueRef::as_ref),
                    slice.to_owned(),
                    expr.span,
                )
            }),
        ),
    );

    env.insert_mut(
        "__str_iter_next",
        intrinsic(
            "__str_iter_next",
            tuple::literal::scope(env),
            &["data", "index", "back", "some", "none"],
            Expr::Builtin(|expr, env| {
                let text = require_backing(env.get("data"), expr.span)?;
                // The private cursor tracks a byte offset, not a character index.
                let next = index_arg(env, expr.span)?.and_then(|offset| {
                    if flag(env, "back") {
                        let c = text.get(..offset)?.chars().next_back()?;
                        return Some((c, offset - c.len_utf8()));
                    }
                    let c = text.get(offset..)?.chars().next()?;
                    Some((c, offset + c.len_utf8()))
                });
                let Some((c, offset)) = next else {
                    return wrap_option(None, env, expr.span);
                };

                let offset = ValueRef::new(Value::Prim(Prim::Uint(offset as u64)));
                let pair =
                    tuple::literal::create(Rc::new([char_value(c), offset]), env, expr.span)?;
                wrap_option(Some(ValueRef::new(pair)), env, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_split_next",
        intrinsic(
            "__str_split_next",
            tuple::literal::scope(env),
            &[
                "data",
                "index",
                "count",
                "back",
                "separator",
                "template",
                "some",
                "none",
            ],
            Expr::Builtin(|expr, env| split_next(env, expr.span)),
        ),
    );
    env.insert_mut(
        "__str_line_next",
        intrinsic(
            "__str_line_next",
            tuple::literal::scope(env),
            &["data", "index", "count", "back", "template", "some", "none"],
            Expr::Builtin(|expr, env| line_next(env, expr.span)),
        ),
    );

    env.insert_mut(
        "__str_join",
        intrinsic(
            "__str_join",
            Env::new(),
            &["data", "cursor", "advance", "template"],
            Expr::Builtin(|expr, env| {
                let separator = require_backing(env.get("data"), expr.span)?;
                let text = collect_text(env, Some(separator), expr.span)?.ok_or_else(|| {
                    Diagnostic::new(expr.span, "Expected a Str from the iterator")
                })?;
                with_backing(Some(&env["template"]), text, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_from_iter",
        intrinsic(
            "__str_from_iter",
            Env::new(),
            &["cursor", "advance", "template"],
            Expr::Builtin(|expr, env| {
                let text = collect_text(env, None, expr.span)?
                    .ok_or_else(|| Diagnostic::new(expr.span, NON_CHAR_ITEM))?;
                with_backing(Some(&env["template"]), text, expr.span)
            }),
        ),
    );
    env.insert_mut(
        "__str_try_from_iter",
        intrinsic(
            "__str_try_from_iter",
            Env::new(),
            &["cursor", "advance", "template", "ok", "err"],
            Expr::Builtin(|expr, env| {
                let (wrap, text) = match collect_text(env, None, expr.span)? {
                    Some(text) => (&env["ok"], text),
                    None => (&env["err"], NON_CHAR_ITEM.into()),
                };
                let value = with_backing(Some(&env["template"]), text, expr.span)?;
                interp::eval_unary_function(wrap, ValueRef::new(value), expr.span)
            }),
        ),
    );
}
