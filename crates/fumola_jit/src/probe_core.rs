//! ^ticket(1004)/^ticket(1005), the linking probe: the runtime's value operations that compiled code calls (an element,
//! a tuple's field, a size, a push onto an owned array), written ONCE, as mixed_run.rs has them (the same tagged words:
//! a small Nat is odd, (k << 1) | 1; anything else an even index into `vals`). Compiled into the host (called through
//! wasmtime host imports, as today) and into crates/fumola_rt_probe (the runtime as Wasm, called Wasm to Wasm), so the
//! two differ only in the call and in where the bodies run. No wasmtime here.
use fumola_semantics::value::{Value, Value_};
use fumola_syntax::ast::Mut;
use fumola_syntax::shared::{Share, Shared};
use im_rc::Vector;
use num_bigint::BigUint;
use num_traits::ToPrimitive;

const SMALL: u64 = 1 << 62;

pub struct Rt {
    pub vals: Vec<Value_>,
}

impl Default for Rt {
    fn default() -> Self {
        Rt { vals: vec![Value::Unit.share()] }
    }
}

impl Rt {
    fn enc(&mut self, v: Value_) -> i64 {
        if let Value::Nat(n) = &*v {
            if let Some(k) = n.to_u64() {
                if k < SMALL {
                    return ((k << 1) | 1) as i64;
                }
            }
        }
        self.vals.push(v);
        ((self.vals.len() - 1) << 1) as i64
    }
    fn dec(&self, w: i64) -> Value_ {
        if w & 1 == 1 {
            Value::Nat(BigUint::from((w >> 1) as u64)).share()
        } else {
            self.vals[(w >> 1) as usize].clone()
        }
    }
    pub fn mark(&mut self) -> i64 {
        self.vals.len() as i64
    }
    pub fn reset(&mut self, m: i64) -> i64 {
        self.vals.truncate(m as usize);
        0
    }
    /// n pairs (i, i * 7919 mod n), as the bench's elements are pairs of numbers
    pub fn input(&mut self, n: i64) -> i64 {
        let n = n as u64;
        let mut vs = fumola_semantics::arr::Arr::new();
        for i in 0..n {
            let t = Value::Tuple(fumola_semantics::arr![Value::Nat(BigUint::from(i)).share(), Value::Nat(BigUint::from((i * 7919) % n.max(1))).share()]);
            vs.push_back(t.share());
        }
        self.enc(Value::Array(Mut::Const, vs).share())
    }
    pub fn array(&mut self) -> i64 {
        self.enc(Value::Array(Mut::Const, fumola_semantics::arr::Arr::new()).share())
    }
    pub fn index(&mut self, a: i64, i: i64) -> i64 {
        let k = (i >> 1) as usize;
        let x = match &*self.vals[(a >> 1) as usize] {
            Value::Array(_, vs) => vs.get(k).cloned().expect("an index in bounds"),
            _ => panic!("an index into something but an array"),
        };
        self.enc(x)
    }
    pub fn proj(&mut self, t: i64, k: i32) -> i64 {
        let x = match &*self.vals[(t >> 1) as usize] {
            Value::Tuple(vs) => vs.get(k as usize).cloned().expect("a field in bounds"),
            _ => panic!("a projection of something but a tuple"),
        };
        self.enc(x)
    }
    pub fn size(&mut self, a: i64) -> i64 {
        let n = match &*self.vals[(a >> 1) as usize] {
            Value::Array(_, vs) => vs.len() as u64,
            _ => panic!("a size of something but an array"),
        };
        ((n << 1) | 1) as i64
    }
    /// a push onto an owned array: in place when its slot holds the only reference (mixed_run.rs's apush)
    pub fn apush(&mut self, a: i64, v: i64) -> i64 {
        let x = self.dec(v);
        let i = (a >> 1) as usize;
        let unit = self.vals[0].clone();
        let mut cur = std::mem::replace(&mut self.vals[i], unit);
        let done = match Shared::get_mut(&mut cur) {
            Some(Value::Array(_, vs)) => {
                vs.push_back(x.clone());
                true
            }
            _ => false,
        };
        self.vals[i] = cur;
        if done {
            return a;
        }
        let mut vs = match &*self.vals[i] {
            Value::Array(_, vs) => vs.clone(),
            _ => panic!("a push onto something but an array"),
        };
        vs.push_back(x);
        self.enc(Value::Array(Mut::Const, vs).share())
    }
}

/// The "compiled" side: three loops, as compiled code runs them, importing the operations from module `rt`.
/// read: the second field of every element, summed (an index and a proj each); push: every element pushed onto a new
/// owned array (an index and an apush each); size: an array's size read n times.
pub const LOOPS_WAT: &str = r#"(module
  (import "rt" "rt_mark" (func $mark (result i64)))
  (import "rt" "rt_reset" (func $reset (param i64) (result i64)))
  (import "rt" "rt_array" (func $array (result i64)))
  (import "rt" "rt_index" (func $index (param i64 i64) (result i64)))
  (import "rt" "rt_proj" (func $proj (param i64 i32) (result i64)))
  (import "rt" "rt_size" (func $size (param i64) (result i64)))
  (import "rt" "rt_apush" (func $apush (param i64 i64) (result i64)))
  (func $tag (param $i i64) (result i64) (i64.or (i64.shl (local.get $i) (i64.const 1)) (i64.const 1)))
  (func (export "read") (param $a i64) (param $n i64) (result i64) (local $i i64) (local $s i64) (local $m i64)
    (local.set $m (call $mark))
    (block $done (loop $l
      (br_if $done (i64.ge_u (local.get $i) (local.get $n)))
      (local.set $s (i64.add (local.get $s)
        (i64.shr_u (call $proj (call $index (local.get $a) (call $tag (local.get $i))) (i32.const 1)) (i64.const 1))))
      (local.set $i (i64.add (local.get $i) (i64.const 1)))
      (br $l)))
    (drop (call $reset (local.get $m)))
    (local.get $s))
  (func (export "push") (param $a i64) (param $n i64) (result i64) (local $i i64) (local $acc i64) (local $m i64) (local $r i64)
    (local.set $m (call $mark))
    (local.set $acc (call $array))
    (block $done (loop $l
      (br_if $done (i64.ge_u (local.get $i) (local.get $n)))
      (local.set $acc (call $apush (local.get $acc) (call $index (local.get $a) (call $tag (local.get $i)))))
      (local.set $i (i64.add (local.get $i) (i64.const 1)))
      (br $l)))
    (local.set $r (i64.shr_u (call $size (local.get $acc)) (i64.const 1)))
    (drop (call $reset (local.get $m)))
    (local.get $r))
  (func (export "size") (param $a i64) (param $n i64) (result i64) (local $i i64) (local $s i64)
    (block $done (loop $l
      (br_if $done (i64.ge_u (local.get $i) (local.get $n)))
      (local.set $s (i64.add (local.get $s) (i64.shr_u (call $size (local.get $a)) (i64.const 1))))
      (local.set $i (i64.add (local.get $i) (i64.const 1)))
      (br $l)))
    (local.get $s))
)"#;
