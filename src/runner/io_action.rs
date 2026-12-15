use std::io::{self, BufRead, Write};

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic, interp};

#[derive(Debug)]
pub enum ActionError {
    Diagnostic(Diagnostic),
    Output(io::Error),
}

#[derive(Clone)]
pub struct IoConstructors<'src> {
    option: Env<'src>,
    wrapper: DefinitionId<'src>,
    r#return: DefinitionId<'src>,
    getln: DefinitionId<'src>,
    getc: DefinitionId<'src>,
    get_all: DefinitionId<'src>,
    is_eof: DefinitionId<'src>,
    print: DefinitionId<'src>,
    println: DefinitionId<'src>,
    eprint: DefinitionId<'src>,
    eprintln: DefinitionId<'src>,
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
            getln: constructor("Getln")?,
            getc: constructor("Getc")?,
            get_all: constructor("GetAll")?,
            is_eof: constructor("IsEof")?,
            print: constructor("Print")?,
            println: constructor("Println")?,
            eprint: constructor("Eprint")?,
            eprintln: constructor("Eprintln")?,
            bind: constructor("Bind")?,
        })
    }
}

fn read_char(input: &mut impl BufRead) -> io::Result<Option<char>> {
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
    input: impl BufRead,
    output: impl Write,
    diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    let value = interp::eval(expr, env.clone()).map_err(ActionError::Diagnostic)?;
    run_result(
        Spanned::new(value, expr.span),
        &env,
        constructors,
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
    mut input: impl BufRead,
    mut output: impl Write,
    mut diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    if !matches!(&result.value, Value::Struct(wrapper) if wrapper.ctor == constructors.wrapper) {
        return Ok(result.value);
    }

    let mut current = ValueRef::new(result.value);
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
            (id, [])
                if [
                    constructors.getln,
                    constructors.getc,
                    constructors.get_all,
                    constructors.is_eof,
                ]
                .contains(&id) =>
            {
                // High-level console reads show pending prompts before touching stdin.
                output.flush().map_err(ActionError::Output)?;
                diagnostics.flush().map_err(ActionError::Output)?;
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
                } else if id == constructors.getc {
                    let c = read_char(&mut input).map_err(failed)?;
                    option(c.map(|c| ValueRef::new(Value::Prim(Prim::Char(c)))))?
                } else if id == constructors.get_all {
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
            (id, [arg]) if id == constructors.print || id == constructors.println => {
                print(
                    &arg.value,
                    env,
                    span,
                    &mut output,
                    id == constructors.println,
                )?;
                ValueRef::new(Value::Prim(Prim::Unit))
            }
            (id, [arg]) if id == constructors.eprint || id == constructors.eprintln => {
                print(
                    &arg.value,
                    env,
                    span,
                    &mut diagnostics,
                    id == constructors.eprintln,
                )?;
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

        current = ValueRef::new(
            interp::eval_unary_function(&next, value, span).map_err(ActionError::Diagnostic)?,
        );
    }
}

fn print<'src>(
    value: &Value<'src>,
    env: &Env<'src>,
    span: Span,
    mut writer: impl Write,
    newline: bool,
) -> Result<(), ActionError> {
    let rendered =
        interp::eval_nullary_method(value, "to_str", env, span).map_err(ActionError::Diagnostic)?;
    let text = builtin::str::require_str(&rendered, span).map_err(ActionError::Diagnostic)?;

    writer
        .write_all(text.as_bytes())
        .map_err(ActionError::Output)?;

    if newline {
        writer.write_all(b"\n").map_err(ActionError::Output)?;
    }

    Ok(())
}
