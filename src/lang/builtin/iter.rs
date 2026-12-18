use std::rc::Rc;

use super::{array, collections::Counts, intrinsic, str, tuple, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic, interp::callback};

const DATA: &str = "iterator pipeline";

// The original Iter still owns its persistent step and reverse closures.
// Terminals clone this description, so advancing never mutates a saved cursor.
#[derive(Debug, Clone, PartialEq)]
pub struct Pipeline<'s> {
    source: Source<'s>,
    stages: Vec<Stage<'s>>,
}

#[derive(Debug, Clone, PartialEq)]
enum Source<'s> {
    Array(ValueRef<'s>),
    Lines(ValueRef<'s>),
    Range(Prim, Prim),
    Custom(ValueRef<'s>),
}

#[derive(Debug, Clone, PartialEq)]
enum Stage<'s> {
    Map(ValueRef<'s>),
    FilterMap(ValueRef<'s>),
    Take(u64),
}

fn pipeline<'a, 's>(cursor: &'a Value<'s>) -> Option<&'a Pipeline<'s>> {
    let Value::Struct(s) = cursor else {
        return None;
    };
    let Value::Native(NativeValue::Iter(p)) = s.applied_env.get(DATA)?.as_ref() else {
        return None;
    };
    Some(p)
}

fn attach<'s>(env: &Env<'s>, p: Pipeline<'s>) -> Value<'s> {
    let Value::Struct(mut result) = env["result"].as_ref().clone() else {
        unreachable!()
    };
    result.applied_env.insert_mut(
        DATA,
        ValueRef::new(Value::Native(NativeValue::Iter(Rc::new(p)))),
    );
    Value::Struct(result)
}

pub(super) fn install_source(env: &mut Env<'_>) {
    env.insert_mut(
        "__iter_source",
        intrinsic(
            "__iter_source",
            Env::new(),
            &["source", "result"],
            Expr::Builtin(|_, env| {
                let source = env["source"].clone();
                let Value::Struct(s) = source.as_ref() else {
                    unreachable!()
                };
                let source = if array::contents(s).is_some() {
                    Source::Array(source)
                } else {
                    Source::Lines(source)
                };
                Ok(attach(
                    env,
                    Pipeline {
                        source,
                        stages: vec![],
                    },
                ))
            }),
        ),
    );
}

pub fn install(env: &mut Env<'_>) {
    env.insert_mut(
        "__iter_range",
        intrinsic(
            "__iter_range",
            Env::new(),
            &["start", "end", "result"],
            Expr::Builtin(|_, env| {
                let (Value::Prim(start), Value::Prim(end)) =
                    (env["start"].as_ref(), env["end"].as_ref())
                else {
                    unreachable!()
                };
                Ok(attach(
                    env,
                    Pipeline {
                        source: Source::Range(start.clone(), end.clone()),
                        stages: vec![],
                    },
                ))
            }),
        ),
    );
    macro_rules! adapter {
        ($name:literal, $arg:ident, $stage:expr) => {
            env.insert_mut(
                $name,
                intrinsic(
                    $name,
                    Env::new(),
                    &["cursor", "arg", "result"],
                    Expr::Builtin(|_, env| {
                        let Some(mut p) = pipeline(&env["cursor"]).cloned() else {
                            return Ok(env["result"].as_ref().clone());
                        };
                        let $arg = &env["arg"];
                        p.stages.push($stage);
                        Ok(attach(env, p))
                    }),
                ),
            );
        };
    }
    adapter!("__iter_map", f, Stage::Map(f.clone()));
    adapter!("__iter_filter_map", f, Stage::FilterMap(f.clone()));
    adapter!("__iter_take", n, {
        let Value::Prim(Prim::Uint(n)) = n.as_ref() else {
            unreachable!()
        };
        Stage::Take(*n)
    });
    for (name, op, args) in [
        (
            "__iter_fold",
            Terminal::Fold,
            &["cursor", "advance", "acc", "f"][..],
        ),
        (
            "__iter_reduce",
            Terminal::Reduce,
            &["cursor", "advance", "f", "some", "none"],
        ),
        ("__iter_count", Terminal::Count, &["cursor", "advance"]),
        (
            "__iter_counts",
            Terminal::Counts,
            &["cursor", "advance", "result"],
        ),
        (
            "__iter_counts_by",
            Terminal::Counts,
            &["cursor", "advance", "result", "key"],
        ),
    ] {
        env.insert_mut(name, intrinsic(name, Env::new(), args, Expr::Iter(op)));
    }
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Terminal {
    Fold,
    Reduce,
    Count,
    Array,
    Counts,
}

enum Sink<'s> {
    Accumulate(Option<ValueRef<'s>>),
    Count(u64),
    Array(rpds::Vector<ValueRef<'s>>),
    Counts(Counts<'s>),
}

impl Terminal {
    pub async fn run<'s>(self, env: &Env<'s>, span: Span) -> Result<Value<'s>, Diagnostic> {
        let mut pipeline = pipeline(&env["cursor"])
            .cloned()
            .unwrap_or_else(|| Pipeline {
                source: Source::Custom(env["cursor"].clone()),
                stages: vec![],
            });
        let mut sink = match self {
            Self::Fold | Self::Reduce => Sink::Accumulate(env.get("acc").cloned()),
            Self::Count => Sink::Count(0),
            Self::Array => Sink::Array(rpds::Vector::new()),
            Self::Counts => Sink::Counts(Counts::new(env)),
        };
        let mut offset = 0;
        'pull: loop {
            // A take before a filter can expire on a discarded item. Check all
            // limits before pulling so upstream callbacks are never overrun.
            if pipeline.stages.iter().any(|s| matches!(s, Stage::Take(0))) {
                break;
            }
            let Some(mut item) = pipeline
                .source
                .next(&mut offset, &env["advance"], span)
                .await?
            else {
                break;
            };
            for stage in &mut pipeline.stages {
                match stage {
                    Stage::Take(n) => *n -= 1,
                    Stage::Map(f) => item = ValueRef::new(callback(f, [item], span).await?),
                    Stage::FilterMap(f) => {
                        let result = callback(f, [item], span).await?;
                        let Value::Struct(pair) = result else {
                            continue 'pull;
                        };
                        let Some([value]) = tuple::contents(&pair) else {
                            unreachable!()
                        };
                        item = value.clone();
                    }
                }
            }
            match &mut sink {
                Sink::Count(count) => {
                    *count = count
                        .checked_add(1)
                        .ok_or_else(|| Diagnostic::new(span, "Iterator count overflow"))?
                }
                Sink::Accumulate(acc) => {
                    *acc = Some(match acc.take() {
                        Some(a) => ValueRef::new(callback(&env["f"], [a, item], span).await?),
                        None => item,
                    });
                }
                Sink::Array(items) => items.push_back_mut(item),
                Sink::Counts(counts) => {
                    if let Some(key) = env.get("key") {
                        item = ValueRef::new(callback(key, [item], span).await?);
                    }
                    counts.increment(&item, span)?;
                }
            }
        }
        match sink {
            Sink::Accumulate(acc) if self == Self::Reduce => wrap_option(acc, env, span),
            Sink::Accumulate(acc) => Ok(acc.unwrap().as_ref().clone()),
            Sink::Count(count) => Ok(Value::Prim(Prim::Uint(count))),
            Sink::Array(items) => array::with_backing(env.get("result"), items, span),
            Sink::Counts(counts) => Ok(counts.finish(env)),
        }
    }
}

impl<'s> Source<'s> {
    async fn next(
        &mut self,
        offset: &mut usize,
        advance: &Value<'s>,
        span: Span,
    ) -> Result<Option<ValueRef<'s>>, Diagnostic> {
        Ok(Some(match self {
            Self::Array(array) => {
                let Value::Struct(s) = array.as_ref() else {
                    unreachable!()
                };
                let Some(item) = array::contents(s).unwrap().get(*offset) else {
                    return Ok(None);
                };
                *offset += 1;
                item.clone()
            }
            Self::Lines(text) => {
                let rest = &str::require_str(text, span)?[*offset..];
                if rest.is_empty() {
                    return Ok(None);
                }
                let line = match rest.split_once('\n') {
                    Some((raw, _)) => {
                        *offset += raw.len() + 1;
                        raw.strip_suffix('\r').unwrap_or(raw)
                    }
                    None => {
                        *offset += rest.len();
                        rest
                    }
                };
                ValueRef::new(str::with_backing(Some(text), line.to_owned(), span)?)
            }
            Self::Range(start, end) => {
                let item = start.clone();
                match (start, end) {
                    (Prim::Int(a), Prim::Int(b)) if *a < *b => *a += 1,
                    (Prim::Uint(a), Prim::Uint(b)) if *a < *b => *a += 1,
                    _ => return Ok(None),
                }
                ValueRef::new(Value::Prim(item))
            }
            Self::Custom(cursor) => {
                let step = callback(advance, [cursor.clone()], span).await?;
                let Value::Struct(pair) = step else {
                    return Ok(None);
                };
                let Some([item, rest]) = tuple::contents(&pair) else {
                    return Err(Diagnostic::new(span, "Expected an iterator step"));
                };
                *cursor = rest.clone();
                item.clone()
            }
        }))
    }
}
