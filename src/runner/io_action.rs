use std::{
    io::{self, Write},
    rc::Rc,
};

use crate::lang::{declare::*, diagnostic::Diagnostic, interp};

#[derive(Debug)]
pub enum ActionError {
    Diagnostic(Diagnostic),
    Output(io::Error),
}

#[derive(Clone, Copy)]
pub struct IoConstructors<'src> {
    wrapper: DefinitionId<'src>,
    r#return: DefinitionId<'src>,
    print: DefinitionId<'src>,
    eprint: DefinitionId<'src>,
    bind: DefinitionId<'src>,
}

impl<'src> IoConstructors<'src> {
    pub fn from_bindings(env: &Env<'src>, span: Span) -> Result<Self, Diagnostic> {
        // Read the actual exported closures from the trusted bundled module.
        let constructor = |name| match env.get(name).map(Rc::as_ref) {
            Some(Value::Closure(closure)) => Ok(closure.definition().id),
            _ => Err(Diagnostic::new(
                span,
                format!("Expected a constructor for `std.io.{name}`"),
            )),
        };

        Ok(Self {
            wrapper: constructor("Io")?,
            r#return: constructor("Return")?,
            print: constructor("Print")?,
            eprint: constructor("Eprint")?,
            bind: constructor("Bind")?,
        })
    }
}

pub fn eval_and_run<'src>(
    expr: &Spanned<Expr<'src>>,
    env: Env<'src>,
    constructors: Option<IoConstructors<'src>>,
    output: impl Write,
    diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    let value = interp::eval(expr, env).map_err(ActionError::Diagnostic)?;
    let Some(constructors) = constructors else {
        return Ok(value);
    };

    run_result(
        Spanned::new(value, expr.span),
        constructors,
        output,
        diagnostics,
    )
}

/// Runs only a direct, top-level `Io(plan)`. An `Io` returned by the plan
/// itself is just a result value and is not run again.
fn run_result<'src>(
    result: Spanned<Value<'src>>,
    constructors: IoConstructors<'src>,
    mut output: impl Write,
    mut diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    if !matches!(&result.value, Value::Struct(wrapper) if wrapper.ctor == constructors.wrapper) {
        return Ok(result.value);
    }

    let mut current = Rc::new(result.value);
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
            (id, [arg]) if id == constructors.r#return => Rc::clone(&arg.value),
            (id, [arg]) if id == constructors.print => {
                writeln!(output, "{}", arg.value).map_err(ActionError::Output)?;
                Rc::new(Value::Prim(Prim::Unit))
            }
            (id, [arg]) if id == constructors.eprint => {
                writeln!(diagnostics, "{}", arg.value).map_err(ActionError::Output)?;
                Rc::new(Value::Prim(Prim::Unit))
            }
            (id, [first, next]) if id == constructors.bind => {
                let next = match next.value.as_ref() {
                    Value::Closure(next) if next.definition().params.len() == 1 => next,
                    _ => {
                        return Err(ActionError::Diagnostic(Diagnostic::new(
                            span,
                            "Expected a unary function in `Bind(first, next)`",
                        )));
                    }
                };
                pending.push(next.clone());
                current = Rc::clone(&first.value);
                continue;
            }
            _ => {
                return Err(ActionError::Diagnostic(Diagnostic::new(
                    span,
                    "Expected an IO plan (`Return`, `Print`, `Eprint`, or `Bind`)",
                )));
            }
        };

        let Some(next) = pending.pop() else {
            return Ok(value.as_ref().clone());
        };

        current = Rc::new(
            interp::eval_unary_closure(&next, value, span).map_err(ActionError::Diagnostic)?,
        );
    }
}
