use super::{array, collections, flag, integer_arg, intrinsic, str, tuple};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

const DEBUG_METHOD: &str = "to_formatted_dbg_str";

fn count(value: &ValueRef<'_>, span: Span) -> Result<u16, Diagnostic> {
    u16::try_from(integer_arg(Some(value), span)?)
        .map_err(|_| Diagnostic::new(span, "Format width and precision must be in 0..=65535"))
}

pub fn install(env: &mut Env<'_>) {
    env.insert_mut(
        "__debug_format",
        intrinsic(
            "__debug_format",
            Env::new(),
            &[
                "receiver",
                "style",
                "fill",
                "align",
                "width",
                "sign",
                "alternate",
                "zero_pad",
                "precision",
                "options",
                "template",
            ],
            Expr::Builtin(|expr, env| {
                let mut writer = DebugWriter {
                    env,
                    span: expr.span,
                    pretty: flag(env, "alternate"),
                    output: String::new(),
                };
                writer.value(&env["receiver"], 0)?;
                str::with_backing(Some(&env["template"]), writer.output, expr.span)
            }),
        ),
    );
}

pub enum Entry<'a, 'src> {
    Item(&'a ValueRef<'src>),
    Field(&'a StructArg<'src>),
    Pair(&'a ValueRef<'src>, &'a ValueRef<'src>),
}

struct DebugWriter<'a, 'src> {
    env: &'a Env<'src>,
    span: Span,
    pretty: bool,
    output: String,
}

impl<'src> DebugWriter<'_, 'src> {
    fn custom(&mut self, method: &Value<'src>, depth: usize) -> Result<(), Diagnostic> {
        let result = interp::eval_unary_function(method, self.env["options"].clone(), self.span)?;
        let text = str::require_str(&result, self.span).map_err(|_| {
            Diagnostic::new(self.span, format!("`{DEBUG_METHOD}` must return a Str"))
        })?;
        for (i, line) in text.split_inclusive('\n').enumerate() {
            if self.pretty && i > 0 {
                self.indent(depth);
            }
            self.output.push_str(line);
        }
        Ok(())
    }

    fn value(&mut self, value: &Value<'src>, depth: usize) -> Result<(), Diagnostic> {
        stacker::maybe_grow(64 * 1024, 1024 * 1024, || {
            match value {
                Value::Prim(p) => self
                    .output
                    .push_str(&format_primitive(p, self.env, self.span, true)?),
                Value::Struct(s) => {
                    if s.declares_field(DEBUG_METHOD)
                        && let Some(method) =
                            interp::lookup_member(value, DEBUG_METHOD, self.env, self.span)?
                    {
                        self.custom(&method, depth)?;
                    } else if let Some(text) = str::contents(s) {
                        self.output
                            .push_str(&debug_literal(text, self.env, self.span)?);
                    } else if let Some(xs) = array::contents(s) {
                        self.group("[", "]", xs.iter().map(Entry::Item), depth)?;
                    } else if let Some(xs) = tuple::contents(s) {
                        let open = if xs.is_empty() { "Tuple(" } else { "(" };
                        let close = if xs.len() == 1 && !self.pretty {
                            ",)"
                        } else {
                            ")"
                        };
                        self.group(open, close, xs.iter().map(Entry::Item), depth)?;
                    } else if let Some(data) = collections::contents(s) {
                        use collections::Collection::*;
                        let (open, close) = match data {
                            Map(_) | TreeMap(_) | Set(_) | TreeSet(_) => ("{", "}"),
                            Heap(_) | Deque(_) => ("[", "]"),
                        };
                        self.group(open, close, data.debug_entries(), depth)?;
                    } else {
                        self.output.push_str(s.name.unwrap_or("<struct>"));
                        self.group("(", ")", s.args.iter().map(Entry::Field), depth)?;
                    }
                }
                Value::Definition(Definition::Function(f)) => {
                    self.output.push_str("<fn");
                    if let Some(name) = f.definition().rec_name.or(f.name) {
                        self.output.push(' ');
                        self.output.push_str(name);
                    }
                    self.output.push('>');
                }
                Value::Definition(Definition::Module(_)) => self.output.push_str("<mod>"),
                Value::Template(_) => self.output.push_str("<template>"),
                Value::Native(NativeValue::FileHandle(_)) => self.output.push_str("<file handle>"),
                Value::Native(NativeValue::Str(text)) => self.output.push_str(&format!("{text:?}")),
                Value::Native(_) | Value::Import(_) => self.output.push_str(&value.to_string()),
            }
            Ok(())
        })
    }

    fn group<'a>(
        &mut self,
        open: &str,
        close: &str,
        entries: impl Iterator<Item = Entry<'a, 'src>>,
        depth: usize,
    ) -> Result<(), Diagnostic>
    where
        'src: 'a,
    {
        self.output.push_str(open);
        let mut first = true;
        for entry in entries {
            if self.pretty {
                self.newline(depth + 1);
            } else if !first {
                self.output.push_str(", ");
            }
            let value = match entry {
                Entry::Item(value) => value,
                Entry::Field(arg) => {
                    if let Some(name) = arg.name {
                        self.output.push_str(name);
                        self.output.push('=');
                    }
                    &arg.value
                }
                Entry::Pair(key, value) => {
                    self.value(key, depth + 1)?;
                    self.output.push_str(": ");
                    value
                }
            };
            self.value(value, depth + 1)?;
            if self.pretty {
                self.output.push(',');
            }
            first = false;
        }
        if self.pretty && !first {
            self.newline(depth);
        }
        self.output.push_str(close);
        Ok(())
    }

    fn newline(&mut self, depth: usize) {
        self.output.push('\n');
        self.indent(depth);
    }

    fn indent(&mut self, depth: usize) {
        self.output.extend(std::iter::repeat_n(' ', depth * 4));
    }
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

fn debug_literal(
    value: impl std::fmt::Debug,
    env: &Env<'_>,
    span: Span,
) -> Result<String, Diagnostic> {
    if let Some(style) = character(&env["style"]) {
        return Err(unsupported_style(style, span));
    }
    Ok(format!("{value:?}"))
}

pub fn display_text(text: &str, env: &Env<'_>, span: Span) -> Result<String, Diagnostic> {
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

pub fn format_primitive(
    value: &Prim,
    env: &Env<'_>,
    span: Span,
    debug: bool,
) -> Result<String, Diagnostic> {
    use Prim::*;

    match value {
        Char(c) if debug => return debug_literal(c, env, span),
        Char(c) => return display_text(c.encode_utf8(&mut [0; 4]), env, span),
        Bool(_) | Unit => return display_text(&value.to_string(), env, span),
        Int(_) | Uint(_) | Float(_) => {}
    }
    let style = character(&env["style"]);
    let width = usize::from(count(&env["width"], span)?);
    let precision = precision(env, span)?;
    let mut text = match (value, style) {
        (Int(n), None | Some('e' | 'E')) => decimal(n, style, precision),
        (Uint(n), None | Some('e' | 'E')) => decimal(n, style, precision),
        (Float(n), None) if debug && precision.is_none() => format!("{n:?}"),
        (Float(n), None | Some('e' | 'E')) => decimal(n, style, precision),
        (Int(_) | Uint(_), Some(radix)) => {
            // Rust displays signed non-decimal integers in two's complement.
            let n = match value {
                Int(n) => *n as u64,
                Uint(n) => *n,
                _ => unreachable!(),
            };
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
