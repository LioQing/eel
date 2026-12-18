use std::{
    cmp::Ordering,
    hash::{Hash, Hasher},
    rc::Rc,
};

use rpds::{HashTrieMap, HashTrieSet, List, RedBlackTreeMap, RedBlackTreeSet, Vector};

use super::{array, flag, fmt::Entry, index_arg, intrinsic, str, tuple, wrap_option};
use crate::lang::{declare::*, diagnostic::Diagnostic};

// Variant order defines the cross-type order. Never hash captured environments
// or run fallible Eel callbacks from Rust's Eq, Hash or Ord implementations.
#[derive(Debug, PartialEq, Eq, Hash, PartialOrd, Ord)]
enum KeyPart {
    // Sort a sequence before any longer sequence with the same prefix.
    End,
    Unit,
    Bool(bool),
    Int(i64),
    Uint(u64),
    Float(i64),
    Char(char),
    Str(String),
    Tuple,
    Array,
}

// Keep the original Eel value for iteration, sharing the key across versions.
#[derive(Debug, Clone)]
pub struct Keyed<'src> {
    key: Rc<[KeyPart]>,
    value: ValueRef<'src>,
}

impl<'src> Keyed<'src> {
    fn new(value: &ValueRef<'src>, span: Span) -> Result<Self, Diagnostic> {
        use KeyPart::*;
        let invalid = || {
            Diagnostic::new(
                span,
                "Expected a collection key: a non-NaN primitive, Str, tuple or array of keys",
            )
        };
        // A flat key also keeps hashing, comparison and drop off the call stack.
        let mut parts = Vec::new();
        let mut pending = vec![Some(value)];
        while let Some(next) = pending.pop() {
            let Some(item) = next else {
                parts.push(End);
                continue;
            };
            parts.push(match item.as_ref() {
                Value::Prim(Prim::Unit) => Unit,
                Value::Prim(Prim::Bool(x)) => Bool(*x),
                Value::Prim(Prim::Int(x)) => Int(*x),
                Value::Prim(Prim::Uint(x)) => Uint(*x),
                Value::Prim(Prim::Float(x)) if !x.is_nan() => {
                    // As in f64::total_cmp, but both zeros are the same key.
                    let bits = x.to_bits() as i64;
                    Float(if *x == 0.0 {
                        0
                    } else if bits < 0 {
                        bits ^ i64::MAX
                    } else {
                        bits
                    })
                }
                Value::Prim(Prim::Char(x)) => Char(*x),
                Value::Struct(s) => {
                    if let Some(text) = str::contents(s) {
                        Str(text.to_owned())
                    } else if let Some(xs) = tuple::contents(s) {
                        pending.push(None);
                        pending.extend(xs.iter().rev().map(Some));
                        Tuple
                    } else if let Some(xs) = array::contents(s) {
                        pending.push(None);
                        pending.extend(xs.iter().rev().map(Some));
                        Array
                    } else {
                        return Err(invalid());
                    }
                }
                _ => return Err(invalid()),
            });
        }
        Ok(Self {
            key: parts.into(),
            value: value.clone(),
        })
    }
}

impl PartialEq for Keyed<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.key == other.key
    }
}
impl Eq for Keyed<'_> {}
impl Hash for Keyed<'_> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.key.hash(state)
    }
}
impl PartialOrd for Keyed<'_> {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}
impl Ord for Keyed<'_> {
    fn cmp(&self, other: &Self) -> Ordering {
        self.key.cmp(&other.key)
    }
}

// Keep the maximum outside the tree for constant-time peek. Each tree key
// is itself an item, so distinct priorities need no extra list nodes.
#[derive(Debug, Clone, Default, PartialEq)]
pub struct MaxQueue<'src> {
    maximum: Option<Keyed<'src>>,
    rest: RedBlackTreeMap<Keyed<'src>, List<Keyed<'src>>>,
    len: usize,
}

impl<'src> MaxQueue<'src> {
    fn push(&mut self, mut item: Keyed<'src>) {
        self.len += 1;
        let Some(maximum) = &mut self.maximum else {
            self.maximum = Some(item);
            return;
        };
        if item > *maximum {
            std::mem::swap(maximum, &mut item);
        }
        if let Some(duplicates) = self.rest.get_mut(&item) {
            duplicates.push_front_mut(item);
        } else {
            self.rest.insert_mut(item, List::new());
        }
    }

    fn pop(&mut self) -> Option<Keyed<'src>> {
        let item = self.maximum.take()?;
        if let Some((next, duplicates)) = self.rest.last() {
            if let Some(duplicate) = duplicates.first() {
                let duplicate = duplicate.clone();
                self.rest.get_mut(&duplicate).unwrap().drop_first_mut();
                self.maximum = Some(duplicate);
            } else {
                let next = next.clone();
                self.rest.remove_mut(&next);
                self.maximum = Some(next);
            }
        }
        self.len -= 1;
        Some(item)
    }

    fn iter(&self) -> impl Iterator<Item = &Keyed<'src>> {
        self.maximum.iter().chain(
            self.rest
                .iter()
                .rev()
                .flat_map(|(item, duplicates)| duplicates.iter().chain(std::iter::once(item))),
        )
    }
}

// The front half is stored backwards so both ends use vector tail updates.
#[derive(Debug, Clone, Default)]
pub struct DoubleEnded<'src> {
    front: Vector<ValueRef<'src>>,
    back: Vector<ValueRef<'src>>,
}

impl<'src> DoubleEnded<'src> {
    fn len(&self) -> usize {
        self.front.len() + self.back.len()
    }

    fn get(&self, index: usize) -> Option<&ValueRef<'src>> {
        if index < self.front.len() {
            self.front.get(self.front.len() - 1 - index)
        } else {
            self.back.get(index - self.front.len())
        }
    }

    fn iter(&self) -> impl Iterator<Item = &ValueRef<'src>> {
        self.front.iter().rev().chain(self.back.iter())
    }

    fn pop(&mut self, front: bool) -> Option<ValueRef<'src>> {
        let (end, other) = if front {
            (&mut self.front, &mut self.back)
        } else {
            (&mut self.back, &mut self.front)
        };
        if end.is_empty() {
            // Split once rather than reversing the whole deque on each
            // alternating pop. The first element is the one being removed.
            let item = other.first()?.clone();
            let split = other.len().div_ceil(2);
            end.extend(other.iter().take(split).skip(1).rev().cloned());
            *other = other.iter().skip(split).cloned().collect();
            Some(item)
        } else {
            let item = end.last()?.clone();
            end.drop_last_mut();
            Some(item)
        }
    }
}

impl PartialEq for DoubleEnded<'_> {
    fn eq(&self, other: &Self) -> bool {
        self.len() == other.len() && self.iter().eq(other.iter())
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Collection<'src> {
    Map(HashTrieMap<Keyed<'src>, ValueRef<'src>>),
    Set(HashTrieSet<Keyed<'src>>),
    TreeMap(RedBlackTreeMap<Keyed<'src>, ValueRef<'src>>),
    TreeSet(RedBlackTreeSet<Keyed<'src>>),
    Heap(MaxQueue<'src>),
    Deque(DoubleEnded<'src>),
}

fn pair<'src>(
    a: ValueRef<'src>,
    b: ValueRef<'src>,
    env: &Env<'src>,
    span: Span,
) -> Result<ValueRef<'src>, Diagnostic> {
    tuple::literal::create(Rc::new([a, b]), env, span).map(ValueRef::new)
}

impl<'src> Collection<'src> {
    pub fn debug_entries<'a>(&'a self) -> Box<dyn Iterator<Item = Entry<'a, 'src>> + 'a> {
        let pair = |(k, v): (&'a Keyed<'src>, &'a ValueRef<'src>)| Entry::Pair(&k.value, v);
        let item = |k: &'a Keyed<'src>| Entry::Item(&k.value);
        match self {
            Self::Map(xs) => Box::new(xs.iter().map(pair)),
            Self::TreeMap(xs) => Box::new(xs.iter().map(pair)),
            Self::Set(xs) => Box::new(xs.iter().map(item)),
            Self::TreeSet(xs) => Box::new(xs.iter().map(item)),
            Self::Heap(xs) => Box::new(xs.iter().map(item)),
            Self::Deque(xs) => Box::new(xs.iter().map(Entry::Item)),
        }
    }

    fn binding(&self) -> &'static str {
        match self {
            Self::Map(_) => "__map_data",
            Self::Set(_) => "__set_data",
            Self::TreeMap(_) => "__tree_map_data",
            Self::TreeSet(_) => "__tree_set_data",
            Self::Heap(_) => "__heap_data",
            Self::Deque(_) => "__deque_data",
        }
    }

    fn native(self) -> ValueRef<'src> {
        ValueRef::new(Value::Native(NativeValue::Collection(Rc::new(self))))
    }

    fn finish(self, env: &Env<'src>) -> Value<'src> {
        // Each private wrapper passes its own fresh nullary constructor.
        let Value::Struct(result) = env["result"].as_ref() else {
            unreachable!()
        };
        let mut result = result.clone();
        result.applied_env.insert_mut(self.binding(), self.native());
        Value::Struct(result)
    }

    fn len(&self) -> usize {
        match self {
            Self::Map(xs) => xs.size(),
            Self::Set(xs) => xs.size(),
            Self::TreeMap(xs) => xs.size(),
            Self::TreeSet(xs) => xs.size(),
            Self::Heap(xs) => xs.len,
            Self::Deque(xs) => xs.len(),
        }
    }

    fn insert(&mut self, item: &ValueRef<'src>, span: Span) -> Result<(), Diagnostic> {
        match self {
            Self::Map(_) | Self::TreeMap(_) => {
                let Some([key, value]) = (match item.as_ref() {
                    Value::Struct(s) => tuple::contents(s),
                    _ => None,
                }) else {
                    return Err(Diagnostic::new(
                        span,
                        "Expected a (key, value) pair for a map",
                    ));
                };
                let key = Keyed::new(key, span)?;
                match self {
                    Self::Map(xs) => xs.insert_mut(key, value.clone()),
                    Self::TreeMap(xs) => xs.insert_mut(key, value.clone()),
                    _ => unreachable!(),
                };
            }
            Self::Set(xs) => {
                xs.insert_mut(Keyed::new(item, span)?);
            }
            Self::TreeSet(xs) => {
                xs.insert_mut(Keyed::new(item, span)?);
            }
            Self::Heap(xs) => xs.push(Keyed::new(item, span)?),
            Self::Deque(xs) => xs.back.push_back_mut(item.clone()),
        }
        Ok(())
    }

    fn lookup(&self, key: &Keyed<'src>) -> Option<&ValueRef<'src>> {
        match self {
            Self::Map(xs) => xs.get(key),
            Self::TreeMap(xs) => xs.get(key),
            Self::Set(xs) => xs.get(key).map(|k| &k.value),
            Self::TreeSet(xs) => xs.get(key).map(|k| &k.value),
            _ => unreachable!(),
        }
    }

    fn snapshot(&self, env: &Env<'src>, span: Span) -> Result<Value<'src>, Diagnostic> {
        let entry =
            |(k, v): (&Keyed<'src>, &ValueRef<'src>)| pair(k.value.clone(), v.clone(), env, span);
        let items = match self {
            Self::Map(xs) => xs.iter().map(entry).collect::<Result<_, _>>()?,
            Self::TreeMap(xs) => xs.iter().map(entry).collect::<Result<_, _>>()?,
            Self::Set(xs) => xs.iter().map(|k| k.value.clone()).collect(),
            Self::TreeSet(xs) => xs.iter().map(|k| k.value.clone()).collect(),
            Self::Heap(xs) => xs.iter().map(|k| k.value.clone()).collect(),
            Self::Deque(xs) if xs.front.is_empty() => xs.back.clone(),
            Self::Deque(xs) => xs.iter().cloned().collect(),
        };
        array::literal::create(items, env, span)
    }
}

pub fn contents<'a, 'src>(s: &'a Struct<'src>) -> Option<(&'src str, &'a Collection<'src>)> {
    let name = s.name?;
    let binding = match name {
        "Map" => "__map_data",
        "Set" => "__set_data",
        "TreeMap" => "__tree_map_data",
        "TreeSet" => "__tree_set_data",
        "Heap" => "__heap_data",
        "Deque" => "__deque_data",
        _ => return None,
    };
    let Value::Definition(Definition::Function(ctor)) = s.applied_env.get(name)?.as_ref() else {
        return None;
    };
    let Value::Native(NativeValue::Collection(data)) = s.applied_env.get(binding)?.as_ref() else {
        return None;
    };
    (s.ctor == ctor.definition().id).then_some((name, data))
}

// Build directly in the empty Map's trie. No intermediate Eel Map, Option,
// pair or update closure is needed for each entry.
pub(super) struct Counts<'s>(HashTrieMap<Keyed<'s>, ValueRef<'s>>);

impl<'s> Counts<'s> {
    pub(super) fn new(env: &Env<'s>) -> Self {
        let Value::Struct(result) = env["result"].as_ref() else {
            unreachable!()
        };
        let Some((_, Collection::Map(map))) = contents(result) else {
            unreachable!()
        };
        Self(map.clone())
    }

    pub(super) fn increment(&mut self, item: &ValueRef<'s>, span: Span) -> Result<(), Diagnostic> {
        let key = Keyed::new(item, span)?;
        let count = match self.0.get(&key).map(ValueRef::as_ref) {
            None => 1,
            Some(Value::Prim(Prim::Uint(n))) => n
                .checked_add(1)
                .ok_or_else(|| Diagnostic::new(span, "Unsigned integer overflow in counts"))?,
            _ => unreachable!(),
        };
        self.0
            .insert_mut(key, ValueRef::new(Value::Prim(Prim::Uint(count))));
        Ok(())
    }

    pub(super) fn finish(self, env: &Env<'s>) -> Value<'s> {
        Collection::Map(self.0).finish(env)
    }
}

pub fn install(env: &mut Env<'_>) {
    use Collection::*;
    for empty in [
        Map(HashTrieMap::new()),
        Set(HashTrieSet::new()),
        TreeMap(RedBlackTreeMap::new()),
        TreeSet(RedBlackTreeSet::new()),
        Heap(MaxQueue::default()),
        Deque(DoubleEnded::default()),
    ] {
        env.insert_mut(empty.binding(), empty.native());
    }
    let mut scope = tuple::literal::scope(env);
    if let Some(ctor) = env.get(array::literal::CTOR) {
        scope.insert_mut(array::literal::CTOR, ctor.clone());
    }
    macro_rules! operation {
        ($name:literal, [$($arg:literal),*], |$data:ident, $env:ident, $span:ident| $body:expr) => {
            env.insert_mut($name, intrinsic($name, scope.clone(), &["data", $($arg),*],
                Expr::Builtin(|expr, $env| {
                    let $span = expr.span;
                    let Value::Native(NativeValue::Collection(data)) = $env["data"].as_ref() else {
                        return Err(Diagnostic::new($span, "Expected native collection backing"));
                    };
                    let $data = data.as_ref();
                    $body
                })));
        };
    }
    operation!("__collection_len", [], |data, env, span| Ok(Value::Prim(
        Prim::Uint(data.len() as u64)
    )));
    operation!("__collection_array", [], |data, env, span| data
        .snapshot(env, span));
    operation!(
        "__tree_bound",
        ["key", "strict", "some", "none"],
        |data, env, span| {
            use std::ops::Bound::*;
            let key = Keyed::new(&env["key"], span)?;
            let start = if flag(env, "strict") {
                Excluded(key)
            } else {
                Included(key)
            };
            let item = match data {
                TreeSet(xs) => xs.range((start, Unbounded)).next().map(|k| k.value.clone()),
                TreeMap(xs) => xs
                    .range((start, Unbounded))
                    .next()
                    .map(|(k, v)| pair(k.value.clone(), v.clone(), env, span))
                    .transpose()?,
                _ => unreachable!(),
            };
            wrap_option(item, env, span)
        }
    );
    operation!(
        "__tree_range",
        ["start", "end", "before", "after"],
        |data, env, span| {
            use std::ops::Bound::*;
            let start = Keyed::new(&env["start"], span)?;
            let end = Keyed::new(&env["end"], span)?;
            if start > end {
                return array::literal::create(Vector::new(), env, span);
            }
            let lo = if flag(env, "before") {
                Unbounded
            } else {
                Included(start)
            };
            let hi = if flag(env, "after") {
                Unbounded
            } else {
                Excluded(end)
            };
            let items = match data {
                TreeSet(xs) => xs.range((lo, hi)).map(|k| k.value.clone()).collect(),
                TreeMap(xs) => xs
                    .range((lo, hi))
                    .map(|(k, v)| pair(k.value.clone(), v.clone(), env, span))
                    .collect::<Result<_, _>>()?,
                _ => unreachable!(),
            };
            array::literal::create(items, env, span)
        }
    );
    operation!(
        "__collection_from",
        ["items", "result"],
        |data, env, span| {
            let Value::Struct(items) = env["items"].as_ref() else {
                unreachable!()
            };
            let items =
                array::contents(items).ok_or_else(|| Diagnostic::new(span, "Expected an Array"))?;
            let mut updated = data.clone();
            if let Deque(xs) = &mut updated {
                xs.back = items.clone();
            } else {
                for item in items.iter() {
                    updated.insert(item, span)?;
                }
            }
            Ok(updated.finish(env))
        }
    );
    operation!(
        "__collection_insert",
        ["item", "result"],
        |data, env, span| {
            let mut updated = data.clone();
            updated.insert(&env["item"], span)?;
            Ok(updated.finish(env))
        }
    );
    operation!(
        "__collection_remove",
        ["key", "result"],
        |data, env, span| {
            let key = Keyed::new(&env["key"], span)?;
            let mut updated = data.clone();
            match &mut updated {
                Map(xs) => xs.remove_mut(&key),
                TreeMap(xs) => xs.remove_mut(&key),
                Set(xs) => xs.remove_mut(&key),
                TreeSet(xs) => xs.remove_mut(&key),
                _ => unreachable!(),
            };
            Ok(updated.finish(env))
        }
    );
    operation!("__collection_contains", ["key"], |data, env, span| {
        let key = Keyed::new(&env["key"], span)?;
        Ok(Value::Prim(Prim::Bool(data.lookup(&key).is_some())))
    });
    operation!("__map_get", ["key", "some", "none"], |data, env, span| {
        let key = Keyed::new(&env["key"], span)?;
        wrap_option(data.lookup(&key).cloned(), env, span)
    });
    operation!(
        "__deque_set",
        ["index", "item", "result", "some", "none"],
        |data, env, span| {
            let Deque(mut xs) = data.clone() else {
                unreachable!()
            };
            let Some(i) = index_arg(env, span)?.filter(|&i| i < xs.len()) else {
                return wrap_option(None, env, span);
            };
            let front = xs.front.len();
            if i < front {
                xs.front.set_mut(front - 1 - i, env["item"].clone());
            } else {
                xs.back.set_mut(i - front, env["item"].clone());
            }
            wrap_option(Some(ValueRef::new(Deque(xs).finish(env))), env, span)
        }
    );
    operation!("__deque_reverse", ["result"], |data, env, span| {
        let Deque(mut xs) = data.clone() else {
            unreachable!()
        };
        std::mem::swap(&mut xs.front, &mut xs.back);
        Ok(Deque(xs).finish(env))
    });
    operation!(
        "__deque_get",
        ["index", "some", "none"],
        |data, env, span| {
            let Deque(xs) = data else { unreachable!() };
            wrap_option(
                index_arg(env, span)?.and_then(|i| xs.get(i)).cloned(),
                env,
                span,
            )
        }
    );
    operation!(
        "__deque_push_front",
        ["item", "result"],
        |data, env, span| {
            let Deque(mut xs) = data.clone() else {
                unreachable!()
            };
            xs.front.push_back_mut(env["item"].clone());
            Ok(Deque(xs).finish(env))
        }
    );
    operation!(
        "__collection_peek",
        ["front", "some", "none"],
        |data, env, span| {
            let front = flag(env, "front");
            let item = match data {
                Heap(xs) => xs.maximum.as_ref().map(|k| k.value.clone()),
                Deque(xs) if front => xs.front.last().or_else(|| xs.back.first()).cloned(),
                Deque(xs) => xs.back.last().or_else(|| xs.front.first()).cloned(),
                TreeSet(xs) => if front { xs.first() } else { xs.last() }.map(|k| k.value.clone()),
                TreeMap(xs) => if front { xs.first() } else { xs.last() }
                    .map(|(k, v)| pair(k.value.clone(), v.clone(), env, span))
                    .transpose()?,
                _ => unreachable!(),
            };
            wrap_option(item, env, span)
        }
    );
    operation!(
        "__collection_pop",
        ["front", "result", "some", "none"],
        |data, env, span| {
            let mut updated = data.clone();
            let item = match &mut updated {
                Heap(xs) => xs.pop().map(|k| k.value),
                Deque(xs) => xs.pop(flag(env, "front")),
                _ => unreachable!(),
            };
            let result = item
                .map(|x| pair(x, ValueRef::new(updated.finish(env)), env, span))
                .transpose()?;
            wrap_option(result, env, span)
        }
    );
}
