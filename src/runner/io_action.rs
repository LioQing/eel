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

/// Runs only a direct, top-level `Io(plan)`. An `Io` returned by the plan
/// itself is just a result value and is not run again.
pub fn run_result<'src>(
    result: Spanned<Value<'src>>,
    modules: &mut ModuleContext<'_, 'src>,
    mut output: impl Write,
    mut diagnostics: impl Write,
) -> Result<Value<'src>, ActionError> {
    let Value::Struct(wrapper) = &result.value else {
        return Ok(result.value);
    };
    if wrapper.name != Some("Io") {
        return Ok(result.value);
    }
    let [plan] = wrapper.args.as_ref() else {
        return Err(ActionError::Diagnostic(Diagnostic::new(
            result.span,
            "Expected one argument in `Io(plan)`",
        )));
    };

    let mut current = Rc::clone(&plan.value);
    let mut span = result.span;
    let mut pending = Vec::new();
    loop {
        let Value::Struct(plan) = current.as_ref() else {
            return Err(ActionError::Diagnostic(Diagnostic::new(
                span,
                "Expected an IO action struct",
            )));
        };

        let action_name = match plan.ctor {
            DefinitionId::Builtin(name) => Some(name),
            DefinitionId::Source(_) | DefinitionId::Module(_) => plan.name,
        };
        let value = match (action_name, plan.args.as_ref()) {
            (Some("IoReturn"), [arg]) => Rc::clone(&arg.value),
            (Some("Print"), [arg]) => {
                writeln!(output, "{}", arg.value).map_err(ActionError::Output)?;
                Rc::new(Value::Unit)
            }
            (Some("Eprint"), [arg]) => {
                writeln!(diagnostics, "{}", arg.value).map_err(ActionError::Output)?;
                Rc::new(Value::Unit)
            }
            (Some("IoBind"), [first, next]) => {
                let next = match next.value.as_ref() {
                    Value::Closure(next) if next.definition().params.len() == 1 => next,
                    _ => {
                        return Err(ActionError::Diagnostic(Diagnostic::new(
                            plan.body.span,
                            "Expected a unary function in `IoBind(plan, next)`",
                        )));
                    }
                };
                span = plan.body.span;
                pending.push((next.clone(), span));
                current = Rc::clone(&first.value);
                continue;
            }
            (Some(name @ ("IoReturn" | "Print" | "Eprint" | "IoBind")), _) => {
                return Err(ActionError::Diagnostic(Diagnostic::new(
                    span,
                    format!("Wrong number of arguments for IO action `{name}`"),
                )));
            }
            _ => {
                return Err(ActionError::Diagnostic(Diagnostic::new(
                    span,
                    "Expected an IO action (`IoReturn`, `Print`, `Eprint`, or `IoBind`)",
                )));
            }
        };

        let Some((next, call_span)) = pending.pop() else {
            return Ok(value.as_ref().clone());
        };

        current = Rc::new(
            interp::eval_unary_closure(&next, value, call_span, modules)
                .map_err(ActionError::Diagnostic)?,
        );
        span = call_span;
    }
}
