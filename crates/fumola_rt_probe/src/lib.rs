//! The linking probe's runtime side (^ticket(1005)): the same operations as the host's (fumola_jit's probe_core.rs,
//! included by path, one source), built for wasm32 and exported, so a compiled module calls them Wasm to Wasm. One
//! runtime a module instance; Wasm is single-threaded.
#[path = "../../fumola_jit/src/probe_core.rs"]
mod probe_core;
#[path = "../../fumola_jit/src/probe_flat.rs"]
mod probe_flat;
use probe_core::Rt;
use std::cell::RefCell;

thread_local! { static RT: RefCell<Rt> = RefCell::new(Rt::default()); }
fn with<R>(f: impl FnOnce(&mut Rt) -> R) -> R {
    RT.with(|r| f(&mut r.borrow_mut()))
}

#[no_mangle]
pub extern "C" fn rt_mark() -> i64 { with(|r| r.mark()) }
#[no_mangle]
pub extern "C" fn rt_reset(m: i64) -> i64 { with(|r| r.reset(m)) }
#[no_mangle]
pub extern "C" fn rt_input(n: i64) -> i64 { with(|r| r.input(n)) }
#[no_mangle]
pub extern "C" fn rt_array() -> i64 { with(|r| r.array()) }
#[no_mangle]
pub extern "C" fn rt_index(a: i64, i: i64) -> i64 { with(|r| r.index(a, i)) }
#[no_mangle]
pub extern "C" fn rt_proj(t: i64, k: i32) -> i64 { with(|r| r.proj(t, k)) }
#[no_mangle]
pub extern "C" fn rt_size(a: i64) -> i64 { with(|r| r.size(a)) }
#[no_mangle]
pub extern "C" fn rt_apush(a: i64, v: i64) -> i64 { with(|r| r.apush(a, v)) }

// the fixed layout (probe_flat.rs): blocks in this module's memory, which compiled code imports and reads itself
#[no_mangle]
pub extern "C" fn rt_flat_input(n: i64) -> i64 { probe_flat::input(n as u64) as usize as i64 }
#[no_mangle]
pub extern "C" fn rt_flat_array(cap: i64) -> i64 { probe_flat::array(cap as usize) as usize as i64 }
#[no_mangle]
pub extern "C" fn rt_flat_grow(a: i64) -> i64 { unsafe { probe_flat::grow(a as usize as *mut i64) as usize as i64 } }
#[no_mangle]
pub extern "C" fn rt_flat_free(a: i64) -> i64 { unsafe { probe_flat::free(a as usize as *mut i64) }; 0 }
