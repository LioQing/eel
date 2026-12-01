mod prim;
pub mod str;

use std::rc::Rc;

use super::declare::*;

pub use prim::{env, eval_primitive_field, mark_operator_forwarders, with_span};

fn closure<'src>(
    name: &'src str,
    env: Env<'src>,
    params: Vec<Spanned<Patt<'src>>>,
    body: Expr<'src>,
) -> Value<'src> {
    Value::Closure(Closure {
        name: Some(name),
        group: Rc::new(ClosureGroup {
            env,
            members: Box::new([ClosureDef {
                id: DefinitionId::Builtin(name),
                rec_name: None,
                params,
                body: Rc::new(Spanned::new(body, 0..0)),
            }]),
        }),
        member: 0,
    })
}
