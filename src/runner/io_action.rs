use std::io::{self, BufRead, Write};

use crate::lang::{builtin, declare::*, diagnostic::Diagnostic, interp};

#[derive(Debug)]
pub enum ActionError {
    Diagnostic(Diagnostic),
    Output(io::Error),
}

#[derive(Clone, Copy)]
pub struct IoConstructors<'src> {
    wrapper: DefinitionId<'src>,
    r#return: DefinitionId<'src>,
    inputln: DefinitionId<'src>,
    print: DefinitionId<'src>,
    println: DefinitionId<'src>,
    eprint: DefinitionId<'src>,
    eprintln: DefinitionId<'src>,
    bind: DefinitionId<'src>,
}

impl<'src> IoConstructors<'src> {
    pub fn from_bindings(env: &Env<'src>, span: Span) -> Result<Self, Diagnostic> {
        // Read the actual exported closures from the trusted bundled module.
        let constructor = |name| match env.get(name).map(ValueRef::as_ref) {
            Some(Value::Definition(Definition::Function(closure))) => Ok(closure.definition().id),
            _ => Err(Diagnostic::new(
                span,
                format!("Expected a constructor for `std.io.{name}`"),
            )),
        };

        Ok(Self {
            wrapper: constructor("Io")?,
            r#return: constructor("Return")?,
            inputln: constructor("Inputln")?,
            print: constructor("Print")?,
            println: constructor("Println")?,
            eprint: constructor("Eprint")?,
            eprintln: constructor("Eprintln")?,
            bind: constructor("Bind")?,
        })
    }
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
            (id, []) if id == constructors.inputln => {
                output.flush().map_err(ActionError::Output)?;
                diagnostics.flush().map_err(ActionError::Output)?;
                let mut line = String::new();
                input.read_line(&mut line).map_err(|error| {
                    ActionError::Diagnostic(Diagnostic::new(
                        span,
                        format!("Failed to read input: {error}"),
                    ))
                })?;
                if line.ends_with('\n') {
                    line.pop();
                    if line.ends_with('\r') {
                        line.pop();
                    }
                }
                ValueRef::new(
                    builtin::str::literal::create(line.into(), env, span)
                        .map_err(ActionError::Diagnostic)?,
                )
            }
            (id, [arg]) if id == constructors.print || id == constructors.println => {
                let end = if id == constructors.println { "\n" } else { "" };
                write!(output, "{}{end}", arg.value).map_err(ActionError::Output)?;
                ValueRef::new(Value::Prim(Prim::Unit))
            }
            (id, [arg]) if id == constructors.eprint || id == constructors.eprintln => {
                let end = if id == constructors.eprintln {
                    "\n"
                } else {
                    ""
                };
                write!(diagnostics, "{}{end}", arg.value).map_err(ActionError::Output)?;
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
