//! Fumola's arrays (^ticket(1005); ^report(92), Matthew, 2026-12-12: "let's use Vector from im_rc instead of raw arrays").
//!
//! An array is an `im_rc::Vector` of values: a persistent, chunked tree, so splitting, slicing and concatenating share
//! most of their structure, O(log n), where the contiguous buffer of acd12a6 (rung 3, step 2) copied a split's suffix,
//! every slice and every concatenation. Cloning is O(1); a push, a pop and a set copy only the path they change.
//! Compiled code reaches arrays through the host's calls, not by loads from a buffer, so the layout is free to change.

use crate::value::Value_;
use im_rc::Vector;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::hash::{Hash, Hasher};

/// `arr![a, b, c]`: an array of these values.
#[macro_export]
macro_rules! arr {
    ($($x:expr),* $(,)?) => { $crate::arr::Arr::from(vec![$($x),*]) };
}

/// `tup![a, b]`: a tuple's fields, held inline.
#[macro_export]
macro_rules! tup {
    ($($x:expr),* $(,)?) => { <$crate::value::Tup as std::iter::FromIterator<_>>::from_iter([$($x),*]) };
}

#[derive(Clone, Default)]
pub struct Arr {
    v: Vector<Value_>,
}

impl Arr {
    pub fn new() -> Arr {
        Arr { v: Vector::new() }
    }
    /// (kept for callers: a persistent vector has no capacity to reserve)
    pub fn with_capacity(_cap: usize) -> Arr {
        Arr::new()
    }
    pub fn len(&self) -> usize {
        self.v.len()
    }
    pub fn is_empty(&self) -> bool {
        self.v.is_empty()
    }
    pub fn get(&self, i: usize) -> Option<&Value_> {
        self.v.get(i)
    }
    pub fn iter(&self) -> im_rc::vector::Iter<'_, Value_> {
        self.v.iter()
    }
    pub fn last(&self) -> Option<&Value_> {
        self.v.last()
    }
    pub fn push_back(&mut self, x: Value_) {
        self.v.push_back(x);
    }
    pub fn pop_back(&mut self) -> Option<Value_> {
        self.v.pop_back()
    }
    /// Keeps [0, at) here and returns [at, len): both share the tree's nodes, O(log n).
    pub fn split_off(&mut self, at: usize) -> Arr {
        assert!(at <= self.v.len(), "split_off past the end");
        Arr {
            v: self.v.split_off(at),
        }
    }
    /// The other array's elements after these: the two trees joined, O(log n).
    pub fn append(&mut self, other: Arr) {
        self.v.append(other.v);
    }
    /// Replaces element i, copying only the path to it when the tree is shared.
    pub fn set(&mut self, i: usize, x: Value_) -> Value_ {
        assert!(i < self.v.len(), "set past the end");
        self.v.set(i, x)
    }
}

impl std::ops::Index<usize> for Arr {
    type Output = Value_;
    fn index(&self, i: usize) -> &Value_ {
        &self.v[i]
    }
}

impl FromIterator<Value_> for Arr {
    fn from_iter<I: IntoIterator<Item = Value_>>(it: I) -> Arr {
        Arr {
            v: it.into_iter().collect(),
        }
    }
}

impl From<Vec<Value_>> for Arr {
    fn from(v: Vec<Value_>) -> Arr {
        v.into_iter().collect()
    }
}

impl<'a> IntoIterator for &'a Arr {
    type Item = &'a Value_;
    type IntoIter = im_rc::vector::Iter<'a, Value_>;
    fn into_iter(self) -> Self::IntoIter {
        self.v.iter()
    }
}

impl IntoIterator for Arr {
    type Item = Value_;
    type IntoIter = im_rc::vector::ConsumingIter<Value_>;
    fn into_iter(self) -> Self::IntoIter {
        self.v.into_iter()
    }
}

impl PartialEq for Arr {
    fn eq(&self, other: &Arr) -> bool {
        self.v == other.v
    }
}
impl Eq for Arr {}

impl Hash for Arr {
    fn hash<H: Hasher>(&self, h: &mut H) {
        self.v.len().hash(h);
        for x in self.v.iter() {
            x.hash(h);
        }
    }
}

impl std::fmt::Debug for Arr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

impl Serialize for Arr {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        s.collect_seq(self.v.iter())
    }
}

impl<'de> Deserialize<'de> for Arr {
    fn deserialize<D: Deserializer<'de>>(d: D) -> Result<Arr, D::Error> {
        Vec::<Value_>::deserialize(d).map(Arr::from)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::value::Value;
    use fumola_syntax::shared::Share;
    fn n(i: u64) -> Value_ {
        Value::Nat(i.into()).share()
    }
    fn nats(a: &Arr) -> Vec<u64> {
        a.iter()
            .map(|v| match &**v {
                Value::Nat(x) => x.try_into().unwrap(),
                // not a Nat: a value no test expects, so the comparison fails (no panic, docs/panic-audit.md)
                _ => u64::MAX,
            })
            .collect()
    }

    #[test]
    fn a_clone_is_unchanged_by_pushes_to_the_other() {
        let mut a: Arr = (0..3).map(n).collect();
        let b = a.clone();
        a.push_back(n(3));
        assert_eq!(nats(&a), vec![0, 1, 2, 3]);
        assert_eq!(nats(&b), vec![0, 1, 2]);
        let mut b2 = b.clone();
        b2.push_back(n(9));
        assert_eq!(nats(&b2), vec![0, 1, 2, 9]);
        assert_eq!(nats(&a), vec![0, 1, 2, 3]);
    }

    #[test]
    fn pop_split_append_set() {
        let mut a: Arr = (0..10).map(n).collect();
        let keep = a.clone();
        assert_eq!(a.pop_back(), Some(n(9)));
        let r = a.split_off(4);
        assert_eq!(nats(&a), vec![0, 1, 2, 3]);
        assert_eq!(nats(&r), vec![4, 5, 6, 7, 8]);
        a.append(r);
        assert_eq!(nats(&a), (0..9).collect::<Vec<_>>());
        let old = a.set(0, n(100));
        assert_eq!(old, n(0));
        assert_eq!(nats(&a)[0], 100);
        assert_eq!(
            nats(&keep),
            (0..10).collect::<Vec<_>>(),
            "a shared tree is unchanged by a set"
        );
        let mut u: Arr = (0..3).map(n).collect();
        u.set(1, n(7));
        assert_eq!(nats(&u), vec![0, 7, 2]);
        assert_eq!(u.pop_back(), Some(n(2)));
        u.push_back(n(5));
        assert_eq!(nats(&u), vec![0, 7, 5]);
    }

    #[test]
    fn many_pushes_splits_and_appends() {
        let mut a = Arr::new();
        for i in 0..5000 {
            a.push_back(n(i));
        }
        assert_eq!(a.len(), 5000);
        let mut l = a.clone();
        let r = l.split_off(2500);
        assert_eq!(l.len() + r.len(), 5000);
        l.append(r);
        assert_eq!(nats(&l), nats(&a));
        assert_eq!(nats(&a)[4999], 4999);
    }
}
