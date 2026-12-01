mod prim;
pub mod str;
pub mod tuple;

use std::rc::Rc;

use super::declare::*;

pub use prim::{env, eval_primitive_field, mark_operator_forwarders, with_span};

fn intrinsic<'src>(
    name: &'static str,
    env: Env<'src>,
    params: &[&'static str],
    body: Expr<'src>,
) -> Rc<Value<'src>> {
    let params = params
        .iter()
        .map(|name| Spanned::new(Patt::Var(Binder { name, fixity: None }), 0..0))
        .collect();
    Rc::new(closure(name, env, params, body))
}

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
