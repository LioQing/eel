use std::{
    collections::HashMap,
    fs::{File, OpenOptions},
    io::{self, BufRead, BufReader, IsTerminal, Seek, SeekFrom, Write},
};

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic, interp};

#[derive(Debug)]
pub enum ActionError {
    Diagnostic(Diagnostic),
    Output(io::Error),
}

pub struct State<'a> {
    args: &'a [String],
    files: Files,
}

impl<'a> State<'a> {
    pub fn new(args: &'a [String]) -> Self {
        Self {
            args,
            files: Files::default(),
        }
    }
}

#[derive(Default)]
struct Files {
    next: u64,
    open: HashMap<u64, OpenFile>,
}

struct OpenFile {
    stream: BufReader<File>,
    readable: bool,
    writable: bool,
}

impl Write for OpenFile {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        // Seeking through BufReader accounts for unread lookahead and discards it.
        if !self.stream.buffer().is_empty() {
            self.stream.seek(SeekFrom::Current(0))?;
        }
        self.stream.get_mut().write(bytes)
    }

    fn flush(&mut self) -> io::Result<()> {
        self.stream.get_mut().flush()
    }
}

fn error(span: Span, message: &str) -> ActionError {
    ActionError::Diagnostic(Diagnostic::new(span, message))
}

impl Files {
    fn open<'src>(
        &mut self,
        args: &[StructArg<'src>],
        env: &Env<'src>,
        span: Span,
    ) -> Result<ValueRef<'src>, ActionError> {
        let [
            path,
            append,
            create,
            create_new,
            read,
            truncate,
            write,
            ok,
            err,
        ] = args
        else {
            return Err(error(span, "Expected a bundled Open plan"));
        };
        let path = builtin::str::require_str(&path.value, span).map_err(ActionError::Diagnostic)?;
        // Open's constructor patterns have already checked all six flags.
        let flag = |arg: &StructArg| matches!(arg.value.as_ref(), Value::Prim(Prim::Bool(true)));
        let result = OpenOptions::new()
            .append(flag(append))
            .create(flag(create))
            .create_new(flag(create_new))
            .read(flag(read))
            .truncate(flag(truncate))
            .write(flag(write))
            .open(path);
        let (callback, value) = match result {
            Ok(file) => {
                let id = self.next;
                self.next += 1;
                self.open.insert(
                    id,
                    OpenFile {
                        stream: BufReader::new(file),
                        readable: flag(read),
                        writable: flag(write) || flag(append),
                    },
                );
                (ok, Value::Native(NativeValue::FileHandle(id)))
            }
            Err(e) => {
                let message = builtin::str::literal::create(e.to_string().into(), env, span)
                    .map_err(ActionError::Diagnostic)?;
                (err, message)
            }
        };
        interp::eval_unary_function(&callback.value, ValueRef::new(value), span)
            .map(ValueRef::new)
            .map_err(ActionError::Diagnostic)
    }

    fn get(
        &mut self,
        handle: &Value,
        span: Span,
        missing: &str,
    ) -> Result<&mut OpenFile, ActionError> {
        let Value::Native(NativeValue::FileHandle(id)) = handle else {
            return Err(error(span, missing));
        };
        self.open
            .get_mut(id)
            .ok_or_else(|| error(span, "File is closed"))
    }

    fn reader(&mut self, handle: &Value, span: Span) -> Result<&mut dyn BufRead, ActionError> {
        let missing = "File is not open for reading";
        let file = self.get(handle, span, missing)?;
        if !file.readable {
            return Err(error(span, missing));
        }
        Ok(&mut file.stream)
    }

    fn writer(&mut self, handle: &Value, span: Span) -> Result<&mut dyn Write, ActionError> {
        let missing = "File is not open for writing";
        let file = self.get(handle, span, missing)?;
        if !file.writable {
            return Err(error(span, missing));
        }
        Ok(file)
    }

    fn close(&mut self, handle: &Value, span: Span) -> Result<(), ActionError> {
        let Value::Native(NativeValue::FileHandle(id)) = handle else {
            return Err(error(span, "Expected a file handle"));
        };
        self.open
            .remove(id)
            .ok_or_else(|| error(span, "File is closed"))?;
        Ok(())
    }
}

#[derive(Clone)]
pub struct IoConstructors<'src> {
    option: Env<'src>,
    wrapper: DefinitionId<'src>,
    r#return: DefinitionId<'src>,
    args: DefinitionId<'src>,
    random_range: DefinitionId<'src>,
    random_float: DefinitionId<'src>,
    read_char: DefinitionId<'src>,
    read_line: DefinitionId<'src>,
    read_all: DefinitionId<'src>,
    is_eof: DefinitionId<'src>,
    is_terminal: DefinitionId<'src>,
    stdin: DefinitionId<'src>,
    stdout: DefinitionId<'src>,
    stderr: DefinitionId<'src>,
    write: DefinitionId<'src>,
    flush: DefinitionId<'src>,
    open: DefinitionId<'src>,
    close: DefinitionId<'src>,
    bind: DefinitionId<'src>,
}

impl<'src> IoConstructors<'src> {
    pub fn from_bindings(env: &Env<'src>, opt: &Env<'src>, span: Span) -> Result<Self, Diagnostic> {
        // Read the actual exported closures from the trusted bundled module.
        let constructor = |name| match env.get(name).map(ValueRef::as_ref) {
            Some(Value::Definition(Definition::Function(closure))) => Ok(closure.definition().id),
            _ => Err(Diagnostic::new(
                span,
                format!("Expected a constructor for `std.io.{name}`"),
            )),
        };

        let option = opt
            .get("Option")
            .and_then(|value| match value.as_ref() {
                Value::Definition(def) => def.members(),
                _ => None,
            })
            .ok_or_else(|| Diagnostic::new(span, "Expected `std.opt.Option` members"))?;
        Ok(Self {
            option: interp::module_bindings(&option.definition(), span)?.clone(),
            wrapper: constructor("Io")?,
            r#return: constructor("Return")?,
            args: constructor("Args")?,
            random_range: constructor("RandomRange")?,
            random_float: constructor("RandomFloat")?,
            read_char: constructor("ReadChar")?,
            read_line: constructor("ReadLine")?,
            read_all: constructor("ReadAll")?,
            is_eof: constructor("IsEof")?,
            is_terminal: constructor("IsTerminal")?,
            stdin: constructor("Stdin")?,
            stdout: constructor("Stdout")?,
            stderr: constructor("Stderr")?,
            write: constructor("Write")?,
            flush: constructor("Flush")?,
            open: constructor("Open")?,
            close: constructor("Close")?,
            bind: constructor("Bind")?,
        })
    }
}

fn read_char(input: &mut dyn BufRead) -> io::Result<Option<char>> {
    let mut bytes = [0; 4];
    if input.fill_buf()?.is_empty() {
        return Ok(None);
    }
    for n in 1..=bytes.len() {
        input.read_exact(&mut bytes[n - 1..n])?;
        match str::from_utf8(&bytes[..n]) {
            Ok(text) => return Ok(text.chars().next()),
            Err(error) if error.error_len().is_none() => continue,
            Err(error) => return Err(io::Error::new(io::ErrorKind::InvalidData, error)),
        }
    }
    unreachable!("a UTF-8 character occupies at most four bytes")
}

pub fn eval_and_run<'src>(
    expr: &Spanned<Expr<'src>>,
    env: Env<'src>,
    constructors: IoConstructors<'src>,
    state: &mut State<'_>,
    input: impl BufRead,
    output: impl Write,
    diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    let value = interp::eval(expr, env.clone()).map_err(ActionError::Diagnostic)?;
    run_result(
        Spanned::new(value, expr.span),
        &env,
        constructors,
        state,
        input,
        output,
        diagnostics,
    )
}

/// Runs only a direct, top-level `Io(plan)`. An `Io` returned by the plan
/// itself is just a result value and is not run again.
fn run_result<'src>(
    result: Spanned<Value<'src>>,
    env: &Env<'src>,
    constructors: IoConstructors<'src>,
    state: &mut State<'_>,
    mut input: impl BufRead,
    mut output: impl Write,
    mut diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    if !matches!(&result.value, Value::Struct(wrapper) if wrapper.ctor == constructors.wrapper) {
        return Ok(result.value);
    }

    let mut current = ValueRef::new(result.value);
    let files = &mut state.files;
    let span = result.span;
    let mut pending = Vec::new();
    loop {
        let wrapper = match current.as_ref() {
            Value::Struct(wrapper) if wrapper.ctor == constructors.wrapper => wrapper,
            _ => {
                return Err(ActionError::Diagnostic(Diagnostic::new(
                    span,
                    "Expected an IO action wrapped in `Io(plan)`",
                )));
            }
        };

        let [plan] = wrapper.args.as_ref() else {
            return Err(ActionError::Diagnostic(Diagnostic::new(
                span,
                "Expected one argument in `Io(plan)`",
            )));
        };

        let Value::Struct(plan) = plan.value.as_ref() else {
            return Err(ActionError::Diagnostic(Diagnostic::new(
                span,
                "Expected an IO action struct",
            )));
        };

        let value = match (plan.ctor, plan.args.as_ref()) {
            (id, [arg]) if id == constructors.r#return => arg.value.clone(),
            (id, []) if id == constructors.args => {
                let elements = state
                    .args
                    .iter()
                    .map(|arg| {
                        builtin::str::literal::create(arg.clone().into(), env, span)
                            .map(ValueRef::new)
                    })
                    .collect::<Result<_, _>>()
                    .map_err(ActionError::Diagnostic)?;
                ValueRef::new(
                    builtin::array::literal::create(elements, env, span)
                        .map_err(ActionError::Diagnostic)?,
                )
            }
            (id, []) if id == constructors.random_float => {
                ValueRef::new(Value::Prim(Prim::Float(fastrand::f64())))
            }
            (id, [low, high]) if id == constructors.random_range => {
                let draw = match (low.value.as_ref(), high.value.as_ref()) {
                    (Value::Prim(Prim::Int(a)), Value::Prim(Prim::Int(b))) if a < b => {
                        Prim::Int(fastrand::i64(*a..*b))
                    }
                    (Value::Prim(Prim::Uint(a)), Value::Prim(Prim::Uint(b))) if a < b => {
                        Prim::Uint(fastrand::u64(*a..*b))
                    }
                    _ => {
                        return Err(error(
                            span,
                            "Expected integer bounds of the same type with low < high",
                        ));
                    }
                };
                ValueRef::new(Value::Prim(draw))
            }
            (id, [source])
                if [
                    constructors.read_char,
                    constructors.read_line,
                    constructors.read_all,
                    constructors.is_eof,
                ]
                .contains(&id) =>
            {
                let input: &mut dyn BufRead = match source.value.as_ref() {
                    Value::Struct(s) if s.ctor == constructors.stdin => {
                        output.flush().map_err(ActionError::Output)?;
                        diagnostics.flush().map_err(ActionError::Output)?;
                        &mut input
                    }
                    source => files.reader(source, span)?,
                };
                let failed = |error: io::Error| {
                    ActionError::Diagnostic(Diagnostic::new(
                        span,
                        format!("Failed to read input: {error}"),
                    ))
                };
                let string = |text: String| {
                    builtin::str::literal::create(text.into(), env, span)
                        .map(ValueRef::new)
                        .map_err(ActionError::Diagnostic)
                };
                let option = |value| {
                    builtin::wrap_option(value, &constructors.option, span)
                        .map(ValueRef::new)
                        .map_err(ActionError::Diagnostic)
                };
                if id == constructors.is_eof {
                    ValueRef::new(Value::Prim(Prim::Bool(
                        input.fill_buf().map_err(failed)?.is_empty(),
                    )))
                } else if id == constructors.read_char {
                    let c = read_char(input).map_err(failed)?;
                    option(c.map(|c| ValueRef::new(Value::Prim(Prim::Char(c)))))?
                } else if id == constructors.read_all {
                    let mut text = String::new();
                    input.read_to_string(&mut text).map_err(failed)?;
                    string(text)?
                } else {
                    let mut line = String::new();
                    if input.read_line(&mut line).map_err(failed)? == 0 {
                        option(None)?
                    } else {
                        if line.ends_with('\n') {
                            line.pop();
                            if line.ends_with('\r') {
                                line.pop();
                            }
                        }
                        option(Some(string(line)?))?
                    }
                }
            }
            (id, [stream]) if id == constructors.is_terminal => {
                let terminal = match stream.value.as_ref() {
                    Value::Struct(s) if s.ctor == constructors.stdin => io::stdin().is_terminal(),
                    Value::Struct(s) if s.ctor == constructors.stdout => io::stdout().is_terminal(),
                    Value::Struct(s) if s.ctor == constructors.stderr => io::stderr().is_terminal(),
                    _ => {
                        return Err(ActionError::Diagnostic(Diagnostic::new(
                            span,
                            "Expected a standard stream in `IsTerminal(stream)`",
                        )));
                    }
                };
                ValueRef::new(Value::Prim(Prim::Bool(terminal)))
            }
            (id, [target, ..]) if id == constructors.write || id == constructors.flush => {
                let text = if id == constructors.write {
                    Some(
                        builtin::str::require_str(&plan.args[1].value, span)
                            .map_err(ActionError::Diagnostic)?,
                    )
                } else {
                    None
                };
                let write = |writer: &mut dyn Write| match text {
                    Some(text) => writer.write_all(text.as_bytes()),
                    None => writer.flush(),
                };
                match target.value.as_ref() {
                    Value::Struct(s) if s.ctor == constructors.stdout => {
                        write(&mut output).map_err(ActionError::Output)?
                    }
                    Value::Struct(s) if s.ctor == constructors.stderr => {
                        write(&mut diagnostics).map_err(ActionError::Output)?
                    }
                    target => write(files.writer(target, span)?).map_err(|e| {
                        ActionError::Diagnostic(Diagnostic::new(
                            span,
                            format!("File output failed: {e}"),
                        ))
                    })?,
                }
                ValueRef::new(Value::Prim(Prim::Unit))
            }
            (id, args) if id == constructors.open => files.open(args, env, span)?,
            (id, [handle]) if id == constructors.close => {
                files.close(&handle.value, span)?;
                ValueRef::new(Value::Prim(Prim::Unit))
            }
            (id, [first, next]) if id == constructors.bind => {
                if next.value.arity() != Some(1) {
                    return Err(ActionError::Diagnostic(Diagnostic::new(
                        span,
                        "Expected a unary function in `Bind(first, next)`",
                    )));
                }

                pending.push(next.value.clone());
                current = first.value.clone();

                continue;
            }
            _ => {
                return Err(ActionError::Diagnostic(Diagnostic::new(
                    span,
                    "Expected a bundled IO plan",
                )));
            }
        };

        let Some(next) = pending.pop() else {
            return Ok(value.as_ref().clone());
        };

        current = ValueRef::new(interp::eval_unary_function(&next, value, span).map_err(
            |error| {
                ActionError::Diagnostic(error.with_related(span, "While running this IO action"))
            },
        )?);
    }
}
