//! Fumola's arrays in a fixed layout (^ticket(1005), rung 3 step 2).
//!
//! An array is a length and a shared, contiguous buffer of elements:
//!
//! ```text
//!   Arr  { buf: Rc<Buf>, len }        the array value: a prefix of the buffer
//!   Buf  { used, cap, data }          #[repr(C)]: data[0..used] are elements
//! ```
//!
//! Elements below `used` are never moved, and are changed only when the buffer has a single owner,
//! so a borrowed reference to one stays valid while other arrays share the buffer. The buffer never
//! grows in place (it is reallocated into a new buffer instead), so its `data` pointer is fixed for
//! its whole life: compiled code can read `len`, then `data[i]`, with plain loads.
//!
//! What stays cheap, the way the persistent vector made it cheap:
//! - pushing onto an array that ends where its buffer is used up appends in place, even when the
//!   buffer is shared (the others see only their own prefix): an accumulator grows in amortized
//!   O(1) whether or not the interpreter still holds the array it came from;
//! - cloning, popping, and splitting off a prefix are O(1).
//!
//! What copies: pushing onto an array that is a strict prefix of its buffer (someone else pushed
//! past it), setting an element of a shared buffer, a suffix, a slice and a concatenation.

use crate::value::Value_;
use serde::{Deserialize, Deserializer, Serialize, Serializer};
use std::cell::Cell;
use std::hash::{Hash, Hasher};
use std::mem::MaybeUninit;
use std::rc::Rc;

/// `arr![a, b, c]`: an array of these values, in a fixed layout.
#[macro_export]
macro_rules! arr {
    ($($x:expr),* $(,)?) => { $crate::arr::Arr::from(vec![$($x),*]) };
}

/// `tup![a, b]`: a tuple's fields, held inline.
#[macro_export]
macro_rules! tup {
    ($($x:expr),* $(,)?) => { <$crate::value::Tup as std::iter::FromIterator<_>>::from_iter([$($x),*]) };
}

#[repr(C)]
pub struct Buf {
    /// data[0..used] are initialized, and never move.
    used: Cell<usize>,
    cap: usize,
    data: *mut Value_,
}

impl Buf {
    fn with_capacity(cap: usize) -> Buf {
        let cap = cap.max(4);
        let v: Vec<MaybeUninit<Value_>> = Vec::with_capacity(cap);
        let mut v = std::mem::ManuallyDrop::new(v);
        let cap = v.capacity();
        Buf {
            used: Cell::new(0),
            cap,
            data: v.as_mut_ptr() as *mut Value_,
        }
    }
    /// Appends at `used`. The caller has checked `used < cap`.
    fn push_unchecked(&self, x: Value_) {
        let u = self.used.get();
        debug_assert!(u < self.cap);
        unsafe { self.data.add(u).write(x) };
        self.used.set(u + 1);
    }
}

impl Drop for Buf {
    fn drop(&mut self) {
        unsafe {
            let u = self.used.get();
            for i in 0..u {
                std::ptr::drop_in_place(self.data.add(i));
            }
            drop(Vec::<MaybeUninit<Value_>>::from_raw_parts(
                self.data as *mut MaybeUninit<Value_>,
                0,
                self.cap,
            ));
        }
    }
}

#[repr(C)]
pub struct Arr {
    buf: Rc<Buf>,
    len: usize,
}

impl Clone for Arr {
    fn clone(&self) -> Arr {
        Arr {
            buf: self.buf.clone(),
            len: self.len,
        }
    }
}

impl Default for Arr {
    fn default() -> Arr {
        Arr::new()
    }
}

impl Arr {
    pub fn new() -> Arr {
        Arr::with_capacity(4)
    }
    pub fn with_capacity(cap: usize) -> Arr {
        Arr {
            buf: Rc::new(Buf::with_capacity(cap)),
            len: 0,
        }
    }
    pub fn len(&self) -> usize {
        self.len
    }
    pub fn is_empty(&self) -> bool {
        self.len == 0
    }
    pub fn as_slice(&self) -> &[Value_] {
        unsafe { std::slice::from_raw_parts(self.buf.data, self.len) }
    }
    pub fn get(&self, i: usize) -> Option<&Value_> {
        self.as_slice().get(i)
    }
    pub fn iter(&self) -> std::slice::Iter<'_, Value_> {
        self.as_slice().iter()
    }
    pub fn last(&self) -> Option<&Value_> {
        self.as_slice().last()
    }
    /// The buffer's address and the length: what compiled code reads with plain loads.
    pub fn raw_parts(&self) -> (*const Value_, usize) {
        (self.buf.data, self.len)
    }
    /// A fresh buffer holding this array's elements, with room for `extra` more.
    fn reallocate(&mut self, extra: usize) {
        let b = Buf::with_capacity((self.len + extra).max(2 * self.len));
        for x in self.as_slice() {
            b.push_unchecked(x.clone());
        }
        self.buf = Rc::new(b);
    }
    pub fn push_back(&mut self, x: Value_) {
        if self.len != self.buf.used.get() || self.len == self.buf.cap {
            self.reallocate(1);
        }
        self.buf.push_unchecked(x);
        self.len += 1;
    }
    pub fn pop_back(&mut self) -> Option<Value_> {
        if self.len == 0 {
            return None;
        }
        let i = self.len - 1;
        self.len = i;
        // Sole owner, at the end of what is used: take the element out, so the buffer stops holding it.
        if self.buf.used.get() == i + 1 {
            if let Some(b) = Rc::get_mut(&mut self.buf) {
                b.used.set(i);
                return Some(unsafe { b.data.add(i).read() });
            }
        }
        Some(unsafe { (*self.buf.data.add(i)).clone() })
    }
    /// Keeps [0, at) here (sharing the buffer) and returns [at, len) as a new array.
    pub fn split_off(&mut self, at: usize) -> Arr {
        assert!(at <= self.len, "split_off past the end");
        let right: Arr = self.as_slice()[at..].iter().cloned().collect();
        self.len = at;
        right
    }
    pub fn append(&mut self, other: Arr) {
        if self.len != self.buf.used.get() || self.len + other.len > self.buf.cap {
            self.reallocate(other.len);
        }
        for x in other.iter() {
            self.buf.push_unchecked(x.clone());
        }
        self.len += other.len;
    }
    /// Replaces element i, in place when this array is the buffer's only owner.
    pub fn set(&mut self, i: usize, x: Value_) -> Value_ {
        assert!(i < self.len, "set past the end");
        if Rc::get_mut(&mut self.buf).is_none() {
            self.reallocate(0);
        }
        unsafe { std::ptr::replace(self.buf.data.add(i), x) }
    }
}

impl std::ops::Index<usize> for Arr {
    type Output = Value_;
    fn index(&self, i: usize) -> &Value_ {
        &self.as_slice()[i]
    }
}

impl FromIterator<Value_> for Arr {
    fn from_iter<I: IntoIterator<Item = Value_>>(it: I) -> Arr {
        let it = it.into_iter();
        let mut a = Arr::with_capacity(it.size_hint().0);
        for x in it {
            a.push_back(x);
        }
        a
    }
}

impl From<Vec<Value_>> for Arr {
    fn from(v: Vec<Value_>) -> Arr {
        v.into_iter().collect()
    }
}

impl<'a> IntoIterator for &'a Arr {
    type Item = &'a Value_;
    type IntoIter = std::slice::Iter<'a, Value_>;
    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl IntoIterator for Arr {
    type Item = Value_;
    type IntoIter = std::vec::IntoIter<Value_>;
    fn into_iter(self) -> Self::IntoIter {
        self.as_slice().to_vec().into_iter()
    }
}

impl PartialEq for Arr {
    fn eq(&self, other: &Arr) -> bool {
        self.as_slice() == other.as_slice()
    }
}
impl Eq for Arr {}

impl Hash for Arr {
    fn hash<H: Hasher>(&self, h: &mut H) {
        self.as_slice().hash(h)
    }
}

impl std::fmt::Debug for Arr {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

impl Serialize for Arr {
    fn serialize<S: Serializer>(&self, s: S) -> Result<S::Ok, S::Error> {
        self.as_slice().serialize(s)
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
    fn shared_push_appends_in_place_and_others_keep_their_prefix() {
        let mut a: Arr = (0..3).map(n).collect();
        let b = a.clone();
        let p = a.raw_parts().0;
        a.push_back(n(3));
        assert_eq!(nats(&a), vec![0, 1, 2, 3]);
        assert_eq!(nats(&b), vec![0, 1, 2]);
        assert_eq!(a.raw_parts().0, p, "appended in place");
        // b is now a strict prefix: its push copies, and a is unchanged
        let mut b2 = b.clone();
        b2.push_back(n(9));
        assert_eq!(nats(&b2), vec![0, 1, 2, 9]);
        assert_eq!(nats(&a), vec![0, 1, 2, 3]);
        assert_ne!(b2.raw_parts().0, p);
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
            "a shared buffer is copied before a set"
        );
        let mut u: Arr = (0..3).map(n).collect();
        u.set(1, n(7));
        assert_eq!(nats(&u), vec![0, 7, 2]);
        assert_eq!(u.pop_back(), Some(n(2)));
        u.push_back(n(5));
        assert_eq!(nats(&u), vec![0, 7, 5]);
    }

    #[test]
    fn many_pushes_through_growth() {
        let mut a = Arr::new();
        let mut snaps = vec![];
        for i in 0..1000 {
            if i % 97 == 0 {
                snaps.push(a.clone());
            }
            a.push_back(n(i));
        }
        assert_eq!(nats(&a), (0..1000).collect::<Vec<_>>());
        for (j, s) in snaps.iter().enumerate() {
            assert_eq!(nats(s), (0..(j as u64 * 97)).collect::<Vec<_>>());
        }
    }
}
