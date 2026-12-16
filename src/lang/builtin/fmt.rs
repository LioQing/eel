use super::{flag, integer_arg};
use crate::lang::{declare::*, diagnostic::Diagnostic};

fn count(value: &ValueRef<'_>, span: Span) -> Result<u16, Diagnostic> {
    u16::try_from(integer_arg(Some(value), span)?)
        .map_err(|_| Diagnostic::new(span, "Format width and precision must be in 0..=65535"))
}

fn character(value: &ValueRef<'_>) -> Option<char> {
    match value.as_ref() {
        Value::Prim(Prim::Char(c)) => Some(*c),
        _ => None,
    }
}

// Keep integer exponents on Rust's integer formatter, even beyond f64's exact range.
fn decimal<T: std::fmt::Display + std::fmt::LowerExp + std::fmt::UpperExp>(
    value: T,
    style: Option<char>,
    precision: Option<usize>,
) -> String {
    match (style, precision) {
        (Some('e'), Some(p)) => format!("{value:.p$e}"),
        (Some('E'), Some(p)) => format!("{value:.p$E}"),
        (Some('e'), None) => format!("{value:e}"),
        (Some('E'), None) => format!("{value:E}"),
        (_, Some(p)) => format!("{value:.p$}"),
        (_, None) => value.to_string(),
    }
}

fn precision(env: &Env<'_>, span: Span) -> Result<Option<usize>, Diagnostic> {
    match env["precision"].as_ref() {
        Value::Prim(Prim::Unit) => Ok(None),
        _ => Ok(Some(usize::from(count(&env["precision"], span)?))),
    }
}

fn unsupported_style(style: char, span: Span) -> Diagnostic {
    Diagnostic::new(
        span,
        format!("Unsupported format style '{style}' for this value"),
    )
}

pub(super) fn format_text(text: &str, env: &Env<'_>, span: Span) -> Result<String, Diagnostic> {
    if let Some(style) = character(&env["style"]) {
        return Err(unsupported_style(style, span));
    }
    let width = usize::from(count(&env["width"], span)?);
    let text = match precision(env, span)?.and_then(|p| text.char_indices().nth(p)) {
        Some((end, _)) => &text[..end],
        None => text,
    };
    Ok(pad(text.to_owned(), env, width, false))
}

pub(super) fn format_primitive(
    value: &Prim,
    env: &Env<'_>,
    span: Span,
) -> Result<String, Diagnostic> {
    use Prim::*;

    match value {
        Char(c) => return format_text(c.encode_utf8(&mut [0; 4]), env, span),
        Bool(_) | Unit => return format_text(&value.to_string(), env, span),
        Int(_) | Uint(_) | Float(_) => {}
    }
    let style = character(&env["style"]);
    let width = usize::from(count(&env["width"], span)?);
    let precision = precision(env, span)?;
    let mut text = match (value, style) {
        (Int(n), None | Some('e' | 'E')) => decimal(n, style, precision),
        (Uint(n), None | Some('e' | 'E')) => decimal(n, style, precision),
        (Float(n), None | Some('e' | 'E')) => decimal(n, style, precision),
        (Int(_) | Uint(_), Some(radix)) => {
            // Rust displays signed non-decimal integers in two's complement.
            let n = integer_arg(env.get("receiver"), span)? as u64;
            match (radix, flag(env, "alternate")) {
                ('b', false) => format!("{n:b}"),
                ('b', true) => format!("{n:#b}"),
                ('o', false) => format!("{n:o}"),
                ('o', true) => format!("{n:#o}"),
                ('x', false) => format!("{n:x}"),
                ('x', true) => format!("{n:#x}"),
                ('X', false) => format!("{n:X}"),
                ('X', true) => format!("{n:#X}"),
                _ => unreachable!("validated by FormatOptions"),
            }
        }
        (_, Some(c)) => return Err(unsupported_style(c, span)),
        _ => unreachable!("non-numeric primitives handled above"),
    };

    if character(&env["sign"]) == Some('+') && !text.starts_with('-') && text != "NaN" {
        text.insert(0, '+');
    }
    if flag(env, "zero_pad") && width > text.len() {
        let sign = usize::from(text.starts_with(['+', '-']));
        let prefix = if flag(env, "alternate") && matches!(style, Some('b' | 'o' | 'x' | 'X')) {
            2
        } else {
            0
        };
        text.insert_str(sign + prefix, &"0".repeat(width - text.len()));
        return Ok(text);
    }
    Ok(pad(text, env, width, true))
}

fn pad(text: String, env: &Env<'_>, width: usize, numeric: bool) -> String {
    let padding = width.saturating_sub(text.chars().count());
    if padding == 0 {
        return text;
    }
    let left = match character(&env["align"]) {
        Some('<') => 0,
        Some('^') => padding / 2,
        Some('>') => padding,
        _ if numeric => padding,
        _ => 0,
    };
    let fill = character(&env["fill"]).unwrap_or(' ');
    let mut result = String::new();
    result.extend(std::iter::repeat_n(fill, left));
    result.push_str(&text);
    result.extend(std::iter::repeat_n(fill, padding - left));
    result
}
