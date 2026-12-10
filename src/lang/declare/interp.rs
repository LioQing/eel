use super::*;

pub type EvalStack = reblessive::Stack;
pub type EvalFrame = reblessive::Stk;

pub type Env<'src> = rpds::HashTrieMap<&'src str, Rc<Value<'src>>>;

#[derive(Debug, Clone, PartialEq)]
pub struct Binding<'src> {
    pub name: &'src str,
    pub value: Rc<Value<'src>>,
}

pub type Bindings<'src> = Vec<Binding<'src>>;

#[derive(Debug, Clone, PartialEq)]
pub struct StructArg<'src> {
    pub name: Option<&'src str>,
    pub value: Rc<Value<'src>>,
}

pub type StructArgs<'src> = Rc<[StructArg<'src>]>;
