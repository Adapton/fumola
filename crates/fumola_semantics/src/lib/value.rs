use std::fmt::Display;
use std::num::Wrapping;
use std::rc::Rc;
use std::slice::Iter;

use crate::Interruption;
pub use crate::arr::Arr;
/// A tuple's fields, held inside the value: up to four with no allocation of their own (^ticket(1005)).
pub type Tup = smallvec::SmallVec<[Value_; 4]>;
use crate::adapton::{Pointer as AdaptonPointer, Space as AdaptonSpace, Time as AdaptonTime};
use crate::dynamic::Dynamic;
use crate::vm_types::LocalPointer;
use crate::vm_types::{Env, def::Actor as ActorDef, def::CtxId, def::Module as ModuleDef};
use crate::{nyi, type_mismatch};
use fumola_syntax::ast::{
    BinOp, Dec, Decs, Exp, Exp_, Function, Id, Id_, Literal, Mut, Pat_, PrimFunction, QuotedAst,
    ToId, UnOp,
};
use fumola_syntax::shared::{FastClone, Share, Shared};

use im_rc::Vector;
use im_rc::{HashMap, vector};
use num_bigint::{BigInt, BigUint};
use num_traits::ToPrimitive;
use ordered_float::OrderedFloat;
use serde::de::DeserializeOwned;
use serde::{Deserialize, Serialize};
// use float_cmp::ApproxEq; // in case we want to implement the `Eq` trait for `Value`

pub type Result<T = Value, E = ValueError> = std::result::Result<T, E>;

/// Permit sharing and fast concats.
#[derive(Clone, Debug)]
pub struct Text(Vector<Rc<String>>);

impl Text {
    pub fn new(s: String) -> Text {
        Self(vector!(Rc::new(s)))
    }

    #[allow(dead_code)]
    fn into_string(self) -> String {
        self.0.into_iter().map(|s| s.as_ref().clone()).collect()
    }

    pub fn append(&self, other: &Text) -> Text {
        let mut out = self.0.clone();
        out.append(other.0.clone());
        Text(out)
    }
}

impl PartialEq for Text {
    fn eq(&self, other: &Self) -> bool {
        self.to_string() == other.to_string()
    }
}
impl Eq for Text {}

impl std::hash::Hash for Text {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.to_string().hash(state)
    }
}

impl ToString for Text {
    fn to_string(&self) -> String {
        self.clone().into_string()
    }
}

impl<S: Into<String>> From<S> for Text {
    fn from(value: S) -> Self {
        use im_rc::vector;
        Text(vector!(Rc::new(value.into())))
    }
}

impl Serialize for Text {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        self.to_string().serialize(serializer)
    }
}

impl<'de> Deserialize<'de> for Text {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        let s: String = serde::Deserialize::deserialize(deserializer)?;
        Ok(Text::from(s))
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, Hash)]
pub struct FieldValue {
    #[serde(rename = "mut")]
    pub mut_: Mut,
    // pub id: Id,
    pub val: Value_,
}

pub type Symbol_ = Shared<Symbol>;

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, Hash)]
pub enum Symbol {
    Nat(#[serde(with = "crate::serde_utils::biguint")] BigUint),
    Int(#[serde(with = "crate::serde_utils::bigint")] BigInt),
    QuotedAst(QuotedAst),
    UnOp(UnOp, Symbol_),
    BinOp(Symbol_, BinOp, Symbol_),
    Call(Symbol_, Symbol_),
    Id(Id),
    Dot(Symbol_, Symbol_),
}

impl Symbol {
    /// A hash of this symbol that does not depend on the target's pointer
    /// width.
    ///
    /// `#[derive(Hash)]` writes an enum's discriminant as an `isize` -- eight
    /// bytes on x86_64, four on wasm32 -- so the derived hash of a symbol
    /// differs between a native build and a wasm one. That would be invisible
    /// if the hash only chose hash-map buckets, but `prim "symbolLevel"` turns
    /// it into a level-tree level, and a level decides the tree's shape. The
    /// same program therefore built a differently-shaped DCG in the CLI and in
    /// a browser, from byte-identical input, and every graph statistic
    /// downstream of it differed.
    ///
    /// Hashing the source rendering sidesteps the whole class: a `str` hashes
    /// identically on every target, and the rendering already exists and is
    /// canonical. Doing it variant by variant instead would mean making
    /// `UnOp`, `BinOp` and the whole of `QuotedAst` portable one type at a
    /// time, for a primitive used only to balance a tree.
    ///
    /// Two distinct symbols could in principle render alike; that is harmless
    /// here, because a level is a balancing hint and never an identity. Symbol
    /// equality is `PartialEq`, which this does not touch, and neither does it
    /// touch the derived `Hash` that hash maps elsewhere still use.
    pub fn portable_hash(&self) -> u64 {
        use std::hash::Hasher;
        let mut hasher = std::collections::hash_map::DefaultHasher::new();
        hasher.write(crate::format::format_one_line(self).as_bytes());
        hasher.finish()
    }
}

/// A text or character literal's escapes made the characters they stand for, as Motoko's: `\\n`, `\\r`, `\\t`,
/// `\\0`, `\\\\`, `\\"`, `\\'` and `\\u{HEX}`. (Until now a literal's escapes were kept as written, so a
/// program that wrote JSON, as adapton.fumola's IntoJSON does, wrote `\\"` where it meant `"`.) An escape this does
/// not know is kept as written.
pub fn unescape(s: &str) -> String {
    if !s.contains('\\') {
        return s.to_string();
    }
    let mut out = String::with_capacity(s.len());
    let mut it = s.chars().peekable();
    while let Some(c) = it.next() {
        if c != '\\' {
            out.push(c);
            continue;
        }
        match it.next() {
            Some('n') => out.push('\n'),
            Some('r') => out.push('\r'),
            Some('t') => out.push('\t'),
            Some('0') => out.push('\0'),
            Some('\\') => out.push('\\'),
            Some('"') => out.push('"'),
            Some('\'') => out.push('\''),
            Some('u') if it.peek() == Some(&'{') => {
                it.next();
                let hex: String = it.by_ref().take_while(|c| *c != '}').collect();
                match u32::from_str_radix(&hex, 16).ok().and_then(char::from_u32) {
                    Some(ch) => out.push(ch),
                    None => {
                        out.push_str("\\u{");
                        out.push_str(&hex);
                        out.push('}');
                    }
                }
            }
            Some(other) => {
                out.push('\\');
                out.push(other);
            }
            None => out.push('\\'),
        }
    }
    out
}

#[cfg(test)]
mod unescape_tests {
    use super::unescape;
    #[test]
    fn escapes() {
        assert_eq!(unescape(r#"a\"b"#), "a\"b");
        assert_eq!(unescape(r"x\ny\tz"), "x\ny\tz");
        assert_eq!(unescape(r"\\begin"), "\\begin");
        assert_eq!(unescape(r"\u{48}i"), "Hi");
        assert_eq!(unescape(r"\q"), "\\q");
        assert_eq!(unescape("plain"), "plain");
    }
}

pub type Value_ = Shared<Value>;

pub type Pointer = crate::vm_types::Pointer;

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, Hash)]
pub struct ClosedFunction(pub Closed<Function>);

pub type Float = OrderedFloat<f64>;
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum Value {
    Null,
    Bool(bool),
    Unit,
    Nat(#[serde(with = "crate::serde_utils::biguint")] BigUint),
    Int(#[serde(with = "crate::serde_utils::bigint")] BigInt),
    Float(Float),
    Char(char),
    Text(Text),
    Blob(Vec<u8>),
    Array(Mut, Arr),
    Tuple(Tup),
    Object(HashMap<Id, FieldValue>),
    Option(Value_),
    Variant(Id, Option<Value_>),
    /// `var` pointers are implicitly dereferenced (as R-values, but not as L-values).
    Pointer(Pointer),
    /// an opaque pointer is not implicitly dereferenced during evaluation (unlike `var` `Pointer`s).
    Opaque(Pointer),
    Index(Pointer, Value_),
    Function(ClosedFunction),
    PrimFunction(PrimFunction),
    Collection(Collection),
    Dynamic(DynamicValue),
    // DynamicRef(DynamicRef),
    Actor(Actor),
    ActorMethod(ActorMethod),
    Module(ModuleDef),
    QuotedAst(QuotedAst),
    Symbol(Symbol_),
    AdaptonPointer(AdaptonPointer),
    AdaptonTime(AdaptonTime),
    AdaptonSpace(AdaptonSpace),
    /// A run's event history, as the runtime holds it: the `im_rc` structures themselves,
    /// shared rather than converted. `peekHistory` converts a history into ordinary Fumola
    /// values, which is what a scene wants and what a diff cannot afford; this is the other
    /// door. See `adapton::diff`.
    AdaptonHistory(Shared<crate::adapton::graphical::History>),
    /// Every pointer a run named and what it last held, built from a history in Rust. The
    /// operand of `adaptonNodeValsDiff`.
    AdaptonNodeVals(Shared<crate::adapton::diff::NodeVals>),
    Thunk(ThunkBody),
}

// (ticket 549) A value is dropped in a loop, not by recursion. Dropping the last
// holder of a value drops what it holds, and so on down: an option list of
// 100,000 took 100,000 nested calls and overflowed the stack (in wasm a trap,
// which leaves the instance unusable, and the instance keeps its last answer, so
// the next program dropped it). Here a value's own drop takes out the values it
// alone holds through an option, a variant, an index, or an array or tuple small
// enough to sit inline (im_rc's inline vector, so no copy is made), leaving null
// in their place, and drops those one at a time, each giving up its own the same
// way. A value held elsewhere too is only let go of. A record's fields and a
// closure's environment still drop as before: taking a map out would cost an
// allocation on every drop.
impl Drop for Value {
    fn drop(&mut self) {
        let mut taken = Vec::new();
        self.give_up_sole_parts(&mut taken);
        while let Some(mut value) = taken.pop() {
            value.give_up_sole_parts(&mut taken);
        }
    }
}

impl Value {
    /// Moves into `out` each value with parts of its own that this one alone
    /// holds (see the drop above), leaving null in its place. A leaf is left
    /// where it is: it has nothing to drop.
    fn give_up_sole_parts(&mut self, out: &mut Vec<Value>) {
        fn take(part: &mut Value_, out: &mut Vec<Value>) {
            if let Some(value) = part.get_mut() {
                if value.has_parts() {
                    out.push(std::mem::replace(value, Value::Null));
                }
            }
        }
        match self {
            Value::Option(part) | Value::Index(_, part) | Value::Variant(_, Some(part)) => {
                take(part, out)
            }
            Value::Array(_, parts) | Value::Tuple(parts) if parts.is_inline() => {
                for part in parts.iter_mut() {
                    take(part, out)
                }
            }
            _ => {}
        }
    }

    fn has_parts(&self) -> bool {
        matches!(
            self,
            Value::Option(_)
                | Value::Index(..)
                | Value::Variant(_, Some(_))
                | Value::Array(..)
                | Value::Tuple(_)
        )
    }
}

pub type ThunkBody = Closed<Exp_>;

/// Actor value.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct Actor {
    /// Provides the public interface for message sends (for sanity checks, warnings).
    pub def: Option<ActorDef>,
    /// Provides the operational target of message sends.
    pub id: ActorId,
}

/// Actor identifier (key part of an actor value).
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub enum ActorId {
    /// Actor is identified by a local name in the Agent program that creates it.
    Local(Id),
    /// Actor is named by some external source (e.g., `dfx.json`), outside of the source program.
    Alias(Id),
}

/// Actor method value.
#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
pub struct ActorMethod {
    pub actor: ActorId,
    pub method: Id,
}

/*
    Consider the term: [1,2,3].vals().next()

    [1,2,3].vals        <--- ArrayIteratorFunc
    [1,2,3].vals()      <--- ArrayIterator
    [1,3,3].vals().next <--- ArrayIteratorNextFunc

    But, when doing `for (x in [1,2,3].vals()) {...}`
    ArrayIterator is used directly, avoiding the creation of a
    ArrayIteratorNextFunc for each iteration.
*/

#[derive(Clone, Debug, Serialize, Deserialize, Hash, PartialEq, Eq)]
pub struct ArrayIteratorFunc {
    pub array: Arr,
    pub position: LocalPointer,
}

#[derive(Clone, Debug, Serialize, Deserialize, Hash, PartialEq, Eq)]
pub struct ArrayIterator {
    pub array: Arr,
    pub position: LocalPointer,
}

#[derive(Clone, Debug, Serialize, Deserialize, Hash, PartialEq, Eq)]
pub struct ArrayIteratorNextFunc {
    pub array: Arr,
    pub position: LocalPointer,
}

#[derive(Clone, Debug, Serialize, Deserialize, Hash, PartialEq, Eq)]
pub struct ArraySizeFunc {
    pub array_size: usize,
}

// #[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
// pub struct DynamicValue(); // to do --

pub struct DynamicValue(pub Rc<std::cell::RefCell<dyn Dynamic>>);

impl DynamicValue {
    pub fn new<X: Dynamic + Sized + 'static>(x: X) -> Self {
        Self(Rc::new(std::cell::RefCell::new(x)))
    }
    pub fn dynamic(&'_ self) -> std::cell::Ref<'_, dyn Dynamic> {
        self.0.borrow()
    }

    pub fn dynamic_mut(&'_ self) -> std::cell::RefMut<'_, dyn Dynamic> {
        (*self.0).borrow_mut()
    }
}

impl<'a> FastClone<DynamicValue> for &'a DynamicValue {
    fn fast_clone(self) -> DynamicValue {
        self.clone()
    }
}

impl std::fmt::Debug for DynamicValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.0)
    }
}

impl Serialize for DynamicValue {
    fn serialize<S>(&self, ser: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        // to do -- 2025-05-31.
        ser.serialize_str("@DynamicValue(...)")
    }
}

impl<'de> Deserialize<'de> for DynamicValue {
    fn deserialize<D>(_des: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        // A dynamic value is a live Rust object behind an `Rc`; there is
        // nothing in a serialized form to rebuild it from. Said as a serde
        // error, which the caller already handles, rather than as a panic.
        Err(serde::de::Error::custom(
            "a dynamic value cannot be deserialized",
        ))
    }
}

impl Clone for DynamicValue {
    fn clone(&self) -> Self {
        // TODO: replace `Box` with `Rc`
        DynamicValue(Rc::clone(&self.0))
    }
}

impl PartialEq for DynamicValue {
    /// Two dynamic values are the same one, or they are not.
    ///
    /// There is no structural equality to appeal to -- the contents are a Rust
    /// object this module knows nothing about -- so identity is the only
    /// honest answer. Comparing two of them used to stop the VM.
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.0, &other.0)
    }
}
impl Eq for DynamicValue {}

impl std::hash::Hash for DynamicValue {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.borrow().dyn_hash(state)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, Hash)]
pub enum Collection {
    HashMap(#[serde(with = "crate::serde_utils::im_rc_hashmap")] HashMap<Value_, Value_>),
    FastRandIter(FastRandIter),
}

/// Fast randomness, for data used in performance tests.
/// Not appropriate for security-critical randomness.
///
/// See also <https://github.com/dfinity/canister-profiling/tree/main/collections>
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize, Hash)]
pub struct FastRandIter {
    state: Wrapping<u32>,
    size: Option<u32>,
    ind: u32,
}

impl FastRandIter {
    pub fn new(size: Option<u32>, seed: u32) -> FastRandIter {
        FastRandIter {
            size,
            state: Wrapping(seed),
            ind: 0,
        }
    }
    pub fn next(&mut self) -> Option<Value> {
        if let Some(size) = self.size {
            self.ind += 1;
            if self.ind > size {
                return None;
            }
        }
        self.state = (self.state * Wrapping(48271)) % Wrapping(0x7fffffff);
        Some(Value::Nat(BigUint::from(self.state.0)))
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize, Hash)]
pub struct Closed<X> {
    pub ctx: CtxId,
    #[serde(with = "crate::serde_utils::im_rc_hashmap")]
    pub env: Env,
    pub content: X,
}

impl Share for crate::value::Value {
    fn share(self) -> Shared<Self> {
        use crate::value::Value;
        std::thread_local! {
            static UNIT: Shared<Value> = Shared::new(Value::Unit);
            static NULL: Shared<Value> = Shared::new(Value::Null);
            static TRUE: Shared<Value> = Shared::new(Value::Bool(true));
            static FALSE: Shared<Value> = Shared::new(Value::Bool(false));
            // TODO: common literals such as 0, 1, "", etc?
        };
        match self {
            Value::Unit => UNIT.with(|s| s.fast_clone()),
            Value::Null => NULL.with(|s| s.fast_clone()),
            Value::Bool(true) => TRUE.with(|s| s.fast_clone()),
            Value::Bool(false) => FALSE.with(|s| s.fast_clone()),
            _ => Shared::new(self),
        }
    }
}

impl Value {
    pub fn is_quoted_ast(&self) -> bool {
        match self {
            Value::QuotedAst(_) => true,
            _ => false,
        }
    }

    pub fn is_quoted_id(&self) -> bool {
        match self {
            Value::QuotedAst(a) => match a {
                QuotedAst::Id_(_) => true,
                _ => false,
            },
            _ => false,
        }
    }

    pub fn unquote_ast(&self) -> Result<QuotedAst, Interruption> {
        match self {
            Value::QuotedAst(q) => Ok(q.clone()),
            _ => type_mismatch!(file!(), line!()),
        }
    }

    pub fn unquote_pat(&self) -> Result<Pat_, Interruption> {
        match self {
            Value::QuotedAst(QuotedAst::TuplePats(ps)) => match ps.vec.len() {
                1 => Ok(ps.vec[0].clone()),
                n => nyi!(line!(), "unquoting {} patterns where one is expected", n),
            },
            _ => type_mismatch!(file!(), line!()),
        }
    }

    pub fn unquote_exp(&self) -> Result<Exp_, Interruption> {
        match self {
            Value::QuotedAst(QuotedAst::TupleExps(es)) => match es.vec.len() {
                1 => Ok(es.vec[0].clone()),
                n => nyi!(line!(), "unquoting {} expressions where one is expected", n),
            },
            _ => type_mismatch!(file!(), line!()),
        }
    }

    pub fn unquote_id(&self) -> Result<Id_, Interruption> {
        match self {
            Value::QuotedAst(QuotedAst::Id_(i)) => Ok(i.clone()),
            _ => type_mismatch!(file!(), line!()),
        }
    }

    pub fn from_dec(dec: &Dec) -> Result {
        match dec {
            Dec::Exp(e) => Value::from_exp(e.as_ref().data_ref()),
            _ => Err(ValueError::NotAValue),
        }
    }

    pub fn from_decs(decs: &Decs) -> Result {
        if decs.vec.len() > 1 {
            Err(ValueError::NotAValue)
        } else {
            Value::from_dec(decs.vec[0].as_ref().data_ref())
        }
    }

    pub fn from_exp(e: &Exp) -> Result {
        use Exp::*;
        match e {
            Literal(l) => Value::from_literal(l),
            Paren(e) => Value::from_exp(&e.0),
            Annot(_, e, _) => Value::from_exp(&e.0),
            Return(e) => match e {
                Some(e) => Value::from_exp(&e.0),
                None => Ok(Value::Unit),
            },
            Do(e) => Value::from_exp(&e.0),
            // A mode names how the block runs, not what it means, so a region is a
            // literal value exactly when its body is. Not compiler-forced: the
            // catch-all below would have absorbed this silently.
            DoMode(_, e) => Value::from_exp(&e.0),
            Block(decs) => Value::from_decs(decs),
            _ => Err(ValueError::NotAValue),
        }
    }

    pub fn from_literal(l: &Literal) -> Result {
        use Value::*;
        Ok(match l {
            Literal::Null => Null,
            Literal::Bool(b) => Bool(*b),
            Literal::Unit => Unit,
            Literal::Nat(n) => Nat({
                let n = n.replace('_', "");
                if let Some(n) = n.strip_prefix("0x") {
                    use num_traits::Num;
                    BigUint::from_str_radix(n, 16).map_err(|_| ValueError::BigInt)?
                } else {
                    n.parse().map_err(|_| ValueError::BigInt)?
                }
            }),
            // Literal::Int(i) => Int(i.parse()?),
            Literal::Float(n) => {
                Value::Float(n.replace('_', "").parse().map_err(|_| ValueError::Float)?)
            }
            Literal::Char(s) => Char(unescape(&s[1..s.len() - 1]).parse().map_err(|_| ValueError::Char)?),
            Literal::Text(s) => Text(crate::value::Text::from(unescape(&s[1..s.len() - 1]))),
            Literal::Blob(v) => Blob(v.clone()),
        })
    }

    pub fn into_variant_or<E>(&self, err: E) -> Result<(Id, Option<Value_>), E> {
        match self {
            Value::Variant(tag, arg) => Ok((tag.clone(), arg.clone())),
            _ => Err(err),
        }
    }

    pub fn into_tuple_or<E>(&self, err: E) -> Result<Tup, E> {
        match self {
            Value::Tuple(vs) => Ok(vs.clone()),
            _ => Err(err),
        }
    }

    pub fn into_time_or<E>(&self, err: E) -> Result<AdaptonTime, E> {
        match self {
            Value::AdaptonTime(t) => Ok(t.clone()),
            _ => {
                let symbol = self.into_sym_or(err)?;
                Ok(AdaptonTime::Symbol(symbol))
            }
        }
    }

    pub fn into_adapton_pointer_or<E>(&self, err: E) -> Result<AdaptonPointer, E> {
        match self {
            Value::AdaptonPointer(p) => Ok(p.clone()),
            Value::AdaptonSpace(s) => Ok(s.clone()),
            _ => Err(err),
        }
    }

    pub fn into_adapton_history_or<E>(
        &self,
        err: E,
    ) -> Result<Shared<crate::adapton::graphical::History>, E> {
        match self {
            Value::AdaptonHistory(h) => Ok(h.clone()),
            _ => Err(err),
        }
    }

    pub fn into_adapton_node_vals_or<E>(
        &self,
        err: E,
    ) -> Result<Shared<crate::adapton::diff::NodeVals>, E> {
        match self {
            Value::AdaptonNodeVals(nv) => Ok(nv.clone()),
            _ => Err(err),
        }
    }

    pub fn into_text_or<E>(&self, err: E) -> Result<Text, E> {
        match self {
            Value::Text(t) => Ok(t.clone()),
            _ => Err(err),
        }
    }

    pub fn into_bool_or<E>(&self, err: E) -> Result<bool, E> {
        match self {
            Value::Bool(b) => Ok(b.clone()),
            _ => Err(err),
        }
    }

    pub fn into_sym_or<E>(&self, err: E) -> Result<Symbol_, E> {
        match self {
            Value::AdaptonPointer(s) => match s {
                crate::adapton::Space::Symbol(s) => Ok(s.clone()),
                _ => Err(err),
            },
            Value::AdaptonSpace(s) => match s {
                crate::adapton::Space::Symbol(s) => Ok(s.clone()),
                _ => Err(err),
            },
            Value::AdaptonTime(t) => match t {
                crate::adapton::Time::Symbol(s) => Ok(s.clone()),
                _ => Err(err),
            },
            Value::Symbol(s) => Ok(s.clone()),
            Value::Nat(n) => Ok(Shared::new(Symbol::Nat(n.clone()))),
            Value::Int(i) => Ok(Shared::new(Symbol::Int(i.clone()))),
            Value::QuotedAst(QuotedAst::Id_(i)) => {
                // in this very common case, we strip away the position information.
                // unlike more general quoted ASTs, the Ids are meant to reappear without being distinguished by their occurances.
                //
                // Ok(Shared::new(Symbol::QuotedAst(QuotedAst::Id(i.0.clone()))))
                //
                Ok(Shared::new(Symbol::Id(i.0.clone())))
            }
            Value::QuotedAst(q) => Ok(Shared::new(Symbol::QuotedAst(q.clone()))),
            _ => Err(err),
        }
    }
}

impl Value {
    // /// Create a `serde-reflection` representation of the Motoko value.
    // fn reflection_value(&self) -> Result<serde_reflection::Value> {
    //     use serde_reflection::Value::*;
    //     Ok(match self {
    //         Value::Unit => Unit,
    //         Value::Null => Option(None),
    //         Value::Bool(b) => Bool(*b),
    //         Value::Nat(n) => U64(n.to_u64().ok_or(ValueError::BigInt)?.into()),
    //         Value::Int(n) => I64(n.to_i64().ok_or(ValueError::BigInt)?.into()),
    //         Value::Float(f) => F64(f.0),
    //         Value::Char(c) => Char(*c),
    //         Value::Text(s) => Str(s.to_string()),
    //         Value::Blob(b) => Bytes(b.clone()),
    //         Value::Array(_, vs) => Seq(vs
    //             .into_iter()
    //             .map(|v| v.reflection_value())
    //             .collect::<Result<Vec<_>, _>>()?),
    //         Value::Tuple(vs) => Seq(vs
    //             .into_iter()
    //             .map(|v| v.reflection_value())
    //             .collect::<Result<Vec<_>, _>>()?),
    //         Value::Object(m) => {
    //             // let mut map = serde_json::Map::new();
    //             // for (k, v) in m {
    //             //     map.insert(k.to_string(), v.val.json_value()?);
    //             // }
    //             // (map)
    //             Seq(m
    //                 .iter()
    //                 .map(|(k, v)| Seq(vec![Str(k.to_string()), v.reflection_value()]))
    //                 .collect())
    //         }
    //         Value::Option(v) => Option(Some(Box::new(v.as_ref().reflection_value()?))),
    //         Value::Variant(tag, v) => {
    //             // let mut map = serde_json::Map::new();
    //             // map.insert(
    //             //     tag.to_string(),
    //             //     v.as_ref()
    //             //         .map(|v| v.reflection_value())
    //             //         .unwrap_or(Ok(None))?,
    //             // );
    //             // Object(map)
    //             Variant((), ())
    //         }
    //         Value::Pointer(_) => Err(ValueError::ToRust("Pointer".to_string()))?,
    //         Value::Index(_, _) => Err(ValueError::ToRust("Index".to_string()))?,
    //         Value::Function(_) => Err(ValueError::ToRust("Function".to_string()))?,
    //         Value::PrimFunction(_) => Err(ValueError::ToRust("PrimFunction".to_string()))?,
    //         Value::Collection(c) => match c {
    //             // Collection::HashMap(m) => Array(
    //             //     m.iter()
    //             //         .map(|(k, v)| Ok(Array(vec![k.json_value()?, v.json_value()?])))
    //             //         .collect::<Result<Vec<_>, _>>()?,
    //             // ),
    //             Collection::HashMap(m) => Array(
    //                 m.iter()
    //                     .map(|(k, v)| Ok(Array(vec![k.json_value()?, v.json_value()?])))
    //                     .collect::<Result<Vec<_>, _>>()?,
    //             ),
    //             Collection::FastRandIter(..) => {
    //                 Err(ValueError::ToRust("FastRandIter".to_string()))?
    //             }
    //         },
    //     })
    // }

    /// Create a JSON-style representation of the Motoko value.
    fn json_value(&self) -> Result<serde_json::Value> {
        use serde_json::Value::*;
        use serde_json::json;
        Ok(match self {
            Value::Unit => Null,
            Value::Null => Null,
            Value::Bool(b) => Bool(*b),
            Value::Nat(n) => Number(n.to_u64().ok_or(ValueError::BigInt)?.into()),
            Value::Int(n) => Number(n.to_i64().ok_or(ValueError::BigInt)?.into()),
            Value::Float(f) => json!(f.0),
            Value::Char(c) => String(c.to_string()),
            Value::Text(s) => String(s.to_string()),
            Value::Blob(b) => Array(b.iter().map(|u| Number((*u as u64).into())).collect()),
            Value::Array(_, vs) => Array(
                vs.into_iter()
                    .map(|v| v.json_value())
                    .collect::<Result<Vec<_>, _>>()?,
            ),
            Value::Tuple(vs) => Array(
                vs.into_iter()
                    .map(|v| v.json_value())
                    .collect::<Result<Vec<_>, _>>()?,
            ),
            Value::Object(m) => {
                let mut map = serde_json::Map::new();
                for (k, v) in m {
                    map.insert(k.to_string(), v.val.json_value()?);
                }
                Object(map)
            }
            Value::Option(v) => v.as_ref().json_value()?,
            Value::Variant(tag, v) => {
                let mut map = serde_json::Map::new();
                map.insert(
                    tag.to_string(),
                    v.as_ref().map(|v| v.json_value()).unwrap_or(Ok(Null))?,
                );
                Object(map)
            }
            Value::QuotedAst(_) => Err(ValueError::ToRust("QuotedAst".to_string()))?,
            Value::Symbol(_) => Err(ValueError::ToRust("Symbol".to_string()))?,
            Value::AdaptonPointer(_) => Err(ValueError::ToRust("NamedPointer".to_string()))?,
            // Native by design: a host that wants the history as JSON asks for the converted
            // one (`peekHistory`), which is what these forms exist to be an alternative to.
            Value::AdaptonHistory(_) => Err(ValueError::ToRust("AdaptonHistory".to_string()))?,
            Value::AdaptonNodeVals(_) => Err(ValueError::ToRust("AdaptonNodeVals".to_string()))?,
            Value::Thunk(_) => Err(ValueError::ToRust("Thunk".to_string()))?,
            Value::Pointer(_) => Err(ValueError::ToRust("Pointer".to_string()))?,
            Value::Actor(_) => Err(ValueError::ToRust("Actor".to_string()))?,
            Value::ActorMethod(_) => Err(ValueError::ToRust("ActorMethod".to_string()))?,
            Value::Opaque(_) => Err(ValueError::ToRust("Opaque".to_string()))?,
            Value::Index(_, _) => Err(ValueError::ToRust("Index".to_string()))?,
            Value::Function(_) => Err(ValueError::ToRust("Function".to_string()))?,
            Value::PrimFunction(_) => Err(ValueError::ToRust("PrimFunction".to_string()))?,
            Value::Module(_) => Err(ValueError::ToRust("Module".to_string()))?,
            Value::Collection(c) => match c {
                Collection::HashMap(m) => Array(
                    m.iter()
                        .map(|(k, v)| Ok(Array(vec![k.json_value()?, v.json_value()?])))
                        .collect::<Result<Vec<_>, _>>()?,
                ),
                // Collection::HashMap(m) => {
                //     let mut map = serde_json::Map::new();
                //     for (k, v) in m {
                //         map.insert(k.to_rust()?, v.json_value()?);
                //     }
                //     Object(map)
                // }
                Collection::FastRandIter(..) => {
                    Err(ValueError::ToRust("FastRandIter".to_string()))?
                }
            },
            Value::Dynamic(d) => {
                serde_json::to_value(d).map_err(|e| ValueError::ToRust(e.to_string()))?
            }
            Value::AdaptonTime(_time) => Err(ValueError::ToRust("AdaptonTime".to_string()))?,
            Value::AdaptonSpace(_space) => Err(ValueError::ToRust("AdaptonSpace".to_string()))?,
        })
    }

    // /// Create a RON-style representation of the Motoko value.
    // fn ron_value(&self) -> Result<ron::Value> {
    //     use ron::Number::*;
    //     use ron::Value::*;
    //     Ok(match self {
    //         Value::Unit => Unit,
    //         Value::Null => Option(None),
    //         Value::Bool(b) => Bool(*b),
    //         Value::Nat(n) => Number(Integer(n.to_i64().ok_or(ValueError::BigInt)?.into())),
    //         Value::Int(n) => Number(Integer(n.to_i64().ok_or(ValueError::BigInt)?.into())),
    //         Value::Float(f) => Number(Float(ron::value::Float::new(f.0))),
    //         Value::Char(c) => Char(*c),
    //         Value::Text(s) => String(s.to_string()),
    //         Value::Blob(b) => Seq(b.iter().map(|u| Number((*u as u64).into())).collect()),
    //         Value::Array(_, vs) => Seq(vs
    //             .into_iter()
    //             .map(|v| v.ron_value())
    //             .collect::<Result<Vec<_>, _>>()?),
    //         Value::Tuple(vs) => Seq(vs
    //             .into_iter()
    //             .map(|v| v.ron_value())
    //             .collect::<Result<Vec<_>, _>>()?),
    //         Value::Object(m) => {
    //             let mut map = ron::Map::new();
    //             for (k, v) in m {
    //                 map.insert(String(k.to_string()), v.val.ron_value()?);
    //             }
    //             Map(map)
    //         }
    //         Value::Option(v) => Option(Some(Box::new(v.as_ref().ron_value()?))),
    //         Value::Variant(s, v) => {
    //             // let mut map = ron::Map::new();
    //             // map.insert(
    //             //     String(s.to_string()),
    //             //     Option(match v {
    //             //         Some(v) => Some(Box::new(v.as_ref().ron_value()?)),
    //             //         None => None,
    //             //     }),
    //             // );
    //             // Map(map)
    //             println!("{:?}",ron::Value::from_str("Unit()").unwrap().into_rust::<Value>());
    //             let tag = String(s.to_string());
    //             match v {
    //                 Some(v) => Seq(vec![v.as_ref().ron_value()?]),
    //                 // None => Seq(vec![tag]),
    //                 // None => tag,
    //                 None => Seq(vec![]),
    //             }
    //         }
    //         Value::Pointer(_) => Err(ValueError::ToRust("Pointer".to_string()))?,
    //         Value::Index(_, _) => Err(ValueError::ToRust("Index".to_string()))?,
    //         Value::Function(_) => Err(ValueError::ToRust("Function".to_string()))?,
    //         Value::PrimFunction(_) => Err(ValueError::ToRust("PrimFunction".to_string()))?,
    //         Value::Collection(c) => match c {
    //             Collection::HashMap(m) => {
    //                 let mut map = ron::Map::new();
    //                 for (k, v) in m {
    //                     map.insert(k.ron_value()?, v.ron_value()?);
    //                 }
    //                 Map(map)
    //             }
    //             Collection::FastRandIter(..) => {
    //                 Err(ValueError::ToRust("FastRandIter".to_string()))?
    //             }
    //         },
    //     })
    // }

    /// Convert to any deserializable Rust type.
    pub fn to_rust<T: DeserializeOwned>(&self) -> Result<T> {
        serde_json::from_value(self.json_value()?).map_err(|e| ValueError::ToRust(e.to_string()))
    }

    /*
    pub fn to_rust<T: DeserializeOwned>(&self) -> Result<T> {
        // Include paths in error messages
        let s: String = serde_json::to_string(&self.json_value()?).unwrap();
        let des = &mut serde_json::Deserializer::from_str(&s);
        Ok(serde_path_to_error::deserialize(des)
            .map_err(|err| err.to_string())
            .unwrap())
    } */

    pub fn from_rust<T: ToMotoko>(value: T) -> Result {
        value.to_motoko()
    }

    pub fn get_field_or<E>(&self, f: &str, err: E) -> Result<Value_, E> {
        match self {
            Value::Object(m) => {
                // todo -- somehow avoid creating this string just for the lookup.
                // pushing the allocation to the caller usually doesn't help much.
                match m.get(&f.to_id()) {
                    None => Err(err),
                    Some(v) => Ok(v.val.fast_clone()),
                }
            }
            _ => Err(err),
        }
    }

    pub fn object_from(fields: Iter<(&str, Value_)>) -> Value {
        let mut map = HashMap::new();
        for (name, val) in fields {
            let old = map.insert(
                Id::new(name.to_string()),
                FieldValue {
                    mut_: Mut::Const,
                    val: val.clone(),
                },
            );
            assert_eq!(old, None)
        }
        Value::Object(map)
    }
}

pub trait ToMotoko {
    fn to_motoko(self) -> Result;

    fn to_motoko_shared(self) -> Result<Value_>
    where
        Self: Sized,
    {
        Ok(self.to_motoko()?.share())
    }
}

pub struct ValueAnchor(Value_);

impl ValueAnchor {
    pub fn new(v: Value_) -> Self {
        ValueAnchor(v)
    }
    pub fn as_value_(&self) -> Value_ {
        self.0.clone()
    }
}
//
// Unlike unanchored Values, these versions are anchored to one representation,
// and they do not keep re-encoding (re-serializing)
// themselves back into the value structure under the "reifyValue" primitive.
//
impl ToMotoko for ValueAnchor {
    fn to_motoko(self) -> Result {
        Ok(self.0.as_ref().clone())
    }
}

impl<T: Serialize> ToMotoko for T {
    fn to_motoko(self) -> Result {
        // println!("{}",ron::to_string(&self).unwrap());//////
        self.serialize(crate::convert::ser::Serializer)
    }
}

#[derive(Clone, Debug, PartialEq, Eq, Serialize, Deserialize)]
pub enum ValueError {
    Char,
    BigInt,
    Float,
    ToRust(String),
    ToMotoko(String),
    Candid(String),
    NotAValue,
}

impl Display for ValueError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self)
    }
}

impl std::error::Error for ValueError {}

impl serde::ser::Error for ValueError {
    fn custom<T: std::fmt::Display>(msg: T) -> Self {
        ValueError::ToMotoko(msg.to_string())
    }
}

impl serde::de::Error for ValueError {
    fn custom<T: std::fmt::Display>(msg: T) -> Self {
        ValueError::ToRust(msg.to_string())
    }
}

pub fn string_from_value(v: &Value) -> Result<String, Interruption> {
    //Ok(crate::format::format_one_line(v))
    Ok(format!("{:?}", v))
}

#[inline]
pub fn usize_from_biguint(n: &BigUint) -> Result<usize, Interruption> {
    n.to_usize()
        .ok_or(Interruption::ValueError(ValueError::BigInt))
}
