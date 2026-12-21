use core::ops::Deref;
use std::rc::Rc;

use serde::{Deserialize, Serialize};

#[derive(Clone, PartialEq, Eq, Hash)]
pub struct Shared<T: ?Sized> {
    rc: Rc<T>,
}

impl<T: std::fmt::Debug> std::fmt::Debug for Shared<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.rc)
    }
}

impl<T: Serialize> Serialize for Shared<T> {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serde::Serialize::serialize(&self.rc, serializer)
    }
}

impl<'de, T: Clone + Deserialize<'de>> Deserialize<'de> for Shared<T> {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        serde::Deserialize::deserialize(deserializer).map(Shared::new)
    }
}

impl<T: Clone> Shared<T> {
    /// Call `value.share()` to construct a `Shared` value.
    pub fn new(x: T) -> Shared<T> {
        Shared { rc: Rc::new(x) }
    }

    #[inline(always)]
    pub fn get(&self) -> T {
        self.rc.deref().clone()
    }
    pub fn as_ref<'a>(&'a self) -> &'a T {
        self.rc.deref()
    }
    /// The value, mutably, when this is its only reference (for a compiler's in-place update of a value no one
    /// else can see); `None` when it is shared.
    pub fn get_mut(this: &mut Self) -> Option<&mut T> {
        Rc::get_mut(&mut this.rc)
    }
    /// The value's address, for a compiled run that borrows it while something else keeps it alive (^ticket(1005),
    /// direct handles); `clone_from_ptr` makes a reference of its own from it again.
    pub fn as_ptr(this: &Self) -> *const T {
        Rc::as_ptr(&this.rc)
    }
    /// A new reference to the value at `p`, which `as_ptr` gave and which is still alive.
    ///
    /// # Safety
    /// `p` must come from `as_ptr` on a value that some other reference still keeps alive.
    pub unsafe fn clone_from_ptr(p: *const T) -> Shared<T> {
        Rc::increment_strong_count(p);
        Shared { rc: Rc::from_raw(p) }
    }
}

impl<T: ?Sized> Shared<T> {
    /// The value itself, to change in place, when this is its only holder
    /// (`Rc::get_mut`): how a value gives up its parts as it is dropped.
    pub fn get_mut(&mut self) -> Option<&mut T> {
        Rc::get_mut(&mut self.rc)
    }
}

impl<T> Deref for Shared<T> {
    type Target = T;

    #[inline(always)]
    fn deref(&self) -> &T {
        self.rc.deref()
    }
}

impl<T> AsRef<T> for Shared<T> {
    fn as_ref(&self) -> &T {
        self.rc.as_ref()
    }
}

pub trait FastCloneable: Clone {}

impl<T: Clone> FastCloneable for Shared<T> {}
impl<T: Clone> FastCloneable for Rc<T> {}
impl<T: FastCloneable> FastCloneable for Option<T> {}
impl<T: Clone> FastCloneable for im_rc::Vector<T> {}
impl<K: Clone, V: Clone> FastCloneable for im_rc::HashMap<K, V> {}

pub trait FastClone<T>: Clone {
    /// A more explicit alternative to `clone()` (same use case as calling `Rc::clone(_)`).
    fn fast_clone(self) -> T;
}

impl<T: FastCloneable> FastClone<T> for &T {
    fn fast_clone(self) -> T {
        self.clone()
    }
}

pub trait Share {
    /// TODO: gradually minimize the number of calls to this function.
    fn share(self) -> Shared<Self>;
}

// impl<T: Clone> Share<T> for T {
//     fn share(self) -> Shared<T> {
//         Shared::new(self)
//     }
// }

impl<T> PartialOrd for Shared<T>
where
    T: PartialOrd,
{
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        self.rc.partial_cmp(&other.rc)
    }
}

impl<T> Ord for Shared<T>
where
    T: Ord,
{
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.rc.cmp(&other.rc)
    }
}

impl<T: Share> From<T> for Shared<T> {
    fn from(value: T) -> Self {
        value.share()
    }
}

impl<T: Clone> Share for crate::ast::NodeData<T> {
    fn share(self) -> Shared<Self> {
        Shared::new(self)
    }
}

impl Share for String {
    fn share(self) -> Shared<Self> {
        Shared::new(self)
    }
}

use std::panic::{RefUnwindSafe, UnwindSafe};
impl<T: ?Sized> !RefUnwindSafe for Shared<T> {}
impl<T: ?Sized> !UnwindSafe for Shared<T> {}
