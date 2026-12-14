//! Projections: the part of a value an edge depends on (adapton-ml's `Proj`, Adapton/adapton-ml#3).
//!
//! A program often reads a cell only to take one part of what it holds: `E[@c]` where `E` is a tuple's component, a
//! variant's argument, an array's element, or a lookup by key. A projected get (`prim "adaptonGetAt"`, adapton.fumola's
//! `getAt`) records that projection on its edge, with the projected part it saw. When the cell changes, signaling
//! applies the projection to the new contents and marks the edge only if the part it saw changed; a repair compares
//! the projected parts in the same way. Without a projection an edge depends on the whole value, as before.
//!
//! A projection is data, not a closure, so that it can be compared, printed, and written down alike in each of the
//! four implementations (Adapton/adapton-consensus). In Fumola it is an array of steps, applied left to right:
//!
//! - `#field(i)`: a tuple's component `i`, or a variant's argument `i` (its payload's component, when the payload is a
//!   tuple; the payload itself for `i = 0` otherwise), from 0: OCaml's `Field i`;
//! - `#index(i)`: an array's element `i`: `Index i`;
//! - `#key(k)`: in an array of pairs, the value paired with the first key equal to `k`, as an option (`?v`, or `null`
//!   when there is none): `Key k`;
//! - `#pick([p, q, ..])`: several projections of the same value, their parts as a tuple: `Pick ps`.
//!
//! A value without the shape a projection expects (a component past the end, an array where a tuple was) has no such
//! part: `apply` answers `None`, and the part counts as changed.

use crate::value::{Value, Value_};
use crate::Shared;
use num_traits::ToPrimitive;

fn nat(v: &Value_) -> Option<usize> {
    match &**v {
        Value::Nat(n) => n.to_usize(),
        _ => None,
    }
}

fn component(v: &Value_, i: usize) -> Option<Value_> {
    match &**v {
        Value::Tuple(vs) => vs.get(i).cloned(),
        Value::Variant(_, Some(payload)) => match &**payload {
            Value::Tuple(vs) => vs.get(i).cloned(),
            _ if i == 0 => Some(payload.clone()),
            _ => None,
        },
        _ => None,
    }
}

fn element(v: &Value_, i: usize) -> Option<Value_> {
    match &**v {
        Value::Array(_, a) => a.get(i).cloned(),
        _ => None,
    }
}

fn assoc(k: &Value_, v: &Value_) -> Option<Value_> {
    match &**v {
        Value::Array(_, a) => {
            for pair in a.iter() {
                match &**pair {
                    Value::Tuple(kv) if kv.len() == 2 => {
                        if &kv[0] == k {
                            return Some(Shared::new(Value::Option(kv[1].clone())));
                        }
                    }
                    _ => return None,
                }
            }
            Some(Shared::new(Value::Null))
        }
        _ => None,
    }
}

fn step(s: &Value_, v: &Value_) -> Option<Value_> {
    match &**s {
        Value::Variant(tag, Some(arg)) => match tag.string.as_str() {
            "field" => component(v, nat(arg)?),
            "index" => element(v, nat(arg)?),
            "key" => assoc(arg, v),
            "pick" => {
                let ps = match &**arg {
                    Value::Array(_, a) => a,
                    _ => return None,
                };
                let mut parts = crate::value::Tup::new();
                for p in ps.iter() {
                    parts.push(apply(p, v)?);
                }
                if parts.is_empty() {
                    Some(Shared::new(Value::Unit))
                } else {
                    Some(Shared::new(Value::Tuple(parts)))
                }
            }
            _ => None,
        },
        _ => None,
    }
}

/// Whether `p` is a projection: an array of steps, each one of the four forms.
pub fn is_projection(p: &Value_) -> bool {
    match &**p {
        Value::Array(_, steps) => steps.iter().all(|s| match &**s {
            Value::Variant(tag, Some(arg)) => match tag.string.as_str() {
                "field" | "index" => nat(arg).is_some(),
                "key" => true,
                "pick" => match &**arg {
                    Value::Array(_, ps) => ps.iter().all(is_projection),
                    _ => false,
                },
                _ => false,
            },
            _ => false,
        }),
        _ => false,
    }
}

/// The projected part of a value, or `None` when the value does not have the shape the projection expects.
pub fn apply(p: &Value_, v: &Value_) -> Option<Value_> {
    match &**p {
        Value::Array(_, steps) => {
            let mut cur = v.clone();
            for s in steps.iter() {
                cur = step(s, &cur)?;
            }
            Some(cur)
        }
        _ => None,
    }
}
