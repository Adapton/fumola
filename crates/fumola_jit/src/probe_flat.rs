//! ^ticket(1005), the direct-read probe: a fixed layout for the values compiled code reads most, so it can read them
//! with plain loads, no call, no reference-count traffic, no slot per result. Words are i64, as mixed_run's: a small
//! Nat odd ((k << 1) | 1), anything else a pointer to a block (8-aligned, so even).
//!   array: [rc, len, cap, data] and data a separate buffer of `cap` words (it can grow without moving the header)
//!   tuple: [rc, len, field 0, field 1, ...]
//! Shared by crates/fumola_rt_probe (built for wasm32, the blocks in its linear memory) and the probe host (native, for
//! Rust reading the same layout: the floor).
pub const RC: usize = 0;
pub const LEN: usize = 1;
pub const CAP: usize = 2;
pub const DATA: usize = 3;

fn block(words: Vec<i64>) -> *mut i64 {
    Box::leak(words.into_boxed_slice()).as_mut_ptr()
}
pub fn tag(k: u64) -> i64 {
    ((k << 1) | 1) as i64
}
pub fn tuple(fields: &[i64]) -> *mut i64 {
    let mut v = vec![1, fields.len() as i64];
    v.extend_from_slice(fields);
    block(v)
}
pub fn array(cap: usize) -> *mut i64 {
    let cap = cap.max(1);
    let data = block(vec![0; cap]);
    block(vec![1, 0, cap as i64, data as usize as i64])
}
/// n pairs (i, i * 7919 mod n), as probe_core's input
pub fn input(n: u64) -> *mut i64 {
    let a = array(n as usize);
    unsafe {
        let data = *a.add(DATA) as usize as *mut i64;
        for i in 0..n {
            *data.add(i as usize) = tuple(&[tag(i), tag((i * 7919) % n.max(1))]) as usize as i64;
        }
        *a.add(LEN) = n as i64;
    }
    a
}
/// double an array's buffer, in place in its header (compiled code calls this only when len == cap)
pub unsafe fn grow(a: *mut i64) -> *mut i64 {
    let (len, cap) = (*a.add(LEN) as usize, *a.add(CAP) as usize);
    let old = *a.add(DATA) as usize as *mut i64;
    let new = block(vec![0; cap * 2]);
    std::ptr::copy_nonoverlapping(old, new, len);
    drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(old, cap)));
    *a.add(CAP) = (cap * 2) as i64;
    *a.add(DATA) = new as usize as i64;
    a
}
/// free an array this probe made, dropping one count from each element it holds (the elements outlive it here)
pub unsafe fn free(a: *mut i64) {
    let (len, cap) = (*a.add(LEN) as usize, *a.add(CAP) as usize);
    let data = *a.add(DATA) as usize as *mut i64;
    for i in 0..len {
        let w = *data.add(i);
        if w & 1 == 0 && w != 0 {
            let t = w as usize as *mut i64;
            *t.add(RC) -= 1;
        }
    }
    drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(data, cap)));
    drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(a, 4)));
}

/// The compiled side, reading the layout itself from the runtime's memory: the same three loops as probe_core's.
/// read: a bounds check, an element, its field 1 (no call). push: a count up on the element, a store, the runtime called
/// only to grow. size: a load. Pointers are wasm32 addresses kept in i64 words.
pub const DIRECT_WAT: &str = r#"(module
  (import "rt" "memory" (memory 0))
  (import "rt" "rt_flat_array" (func $array (param i64) (result i64)))
  (import "rt" "rt_flat_grow" (func $grow (param i64) (result i64)))
  (import "rt" "rt_flat_free" (func $free (param i64) (result i64)))
  (func $p (param $w i64) (result i32) (i32.wrap_i64 (local.get $w)))
  (func (export "read") (param $a i64) (param $n i64) (result i64) (local $i i64) (local $s i64) (local $len i64) (local $data i32) (local $t i32)
    (local.set $len (i64.load offset=8 (call $p (local.get $a))))
    (local.set $data (call $p (i64.load offset=24 (call $p (local.get $a)))))
    (block $done (loop $l
      (br_if $done (i64.ge_u (local.get $i) (local.get $n)))
      (if (i64.ge_u (local.get $i) (local.get $len)) (then unreachable))
      (local.set $t (call $p (i64.load (i32.add (local.get $data) (i32.shl (i32.wrap_i64 (local.get $i)) (i32.const 3))))))
      (local.set $s (i64.add (local.get $s) (i64.shr_u (i64.load offset=24 (local.get $t)) (i64.const 1))))
      (local.set $i (i64.add (local.get $i) (i64.const 1)))
      (br $l)))
    (local.get $s))
  (func (export "push") (param $a i64) (param $n i64) (result i64) (local $i i64) (local $acc i64) (local $len i64) (local $data i32) (local $x i64) (local $h i32) (local $k i64) (local $r i64)
    (local.set $len (i64.load offset=8 (call $p (local.get $a))))
    (local.set $data (call $p (i64.load offset=24 (call $p (local.get $a)))))
    (local.set $acc (call $array (i64.const 16)))
    (local.set $h (call $p (local.get $acc)))
    (block $done (loop $l
      (br_if $done (i64.ge_u (local.get $i) (local.get $n)))
      (if (i64.ge_u (local.get $i) (local.get $len)) (then unreachable))
      (local.set $x (i64.load (i32.add (local.get $data) (i32.shl (i32.wrap_i64 (local.get $i)) (i32.const 3)))))
      ;; one more holder of the element
      (if (i64.eqz (i64.and (local.get $x) (i64.const 1)))
        (then (i64.store (call $p (local.get $x)) (i64.add (i64.load (call $p (local.get $x))) (i64.const 1)))))
      (local.set $k (i64.load offset=8 (local.get $h)))
      (if (i64.eq (local.get $k) (i64.load offset=16 (local.get $h))) (then (drop (call $grow (local.get $acc)))))
      (i64.store (i32.add (call $p (i64.load offset=24 (local.get $h))) (i32.shl (i32.wrap_i64 (local.get $k)) (i32.const 3))) (local.get $x))
      (i64.store offset=8 (local.get $h) (i64.add (local.get $k) (i64.const 1)))
      (local.set $i (i64.add (local.get $i) (i64.const 1)))
      (br $l)))
    (local.set $r (i64.load offset=8 (local.get $h)))
    (drop (call $free (local.get $acc)))
    (local.get $r))
  (func (export "size") (param $a i64) (param $n i64) (result i64) (local $i i64) (local $s i64)
    (block $done (loop $l
      (br_if $done (i64.ge_u (local.get $i) (local.get $n)))
      (local.set $s (i64.add (local.get $s) (i64.load offset=8 (call $p (local.get $a)))))
      (local.set $i (i64.add (local.get $i) (i64.const 1)))
      (br $l)))
    (local.get $s))
)"#;
