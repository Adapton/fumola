//! Running a compiled module (the `run` feature): wasmtime, and the runtime's side of the imports.
//!
//! The runtime keeps every value compiled code holds a handle to, in a table that grows for the length of one run
//! (no collection: a run is one benchmark program). Small Nats never reach it; see the tagging in `lib.rs`.

use fumola_semantics::value::{Value, Value_};
use fumola_syntax::ast::Mut;
use fumola_syntax::shared::Share;
use im_rc::Vector;
use num_bigint::{BigInt, BigUint};
use num_traits::{ToPrimitive, Zero};
use wasmtime::{Caller, Engine, Linker, Module as WModule, Store};

pub struct Host {
    vals: Vec<Value_>,
    prims: Vec<String>,
}

const SMALL: u64 = 1 << 62;

impl Host {
    fn enc(&mut self, v: Value_) -> i64 {
        if let Value::Nat(n) = &*v {
            if let Some(k) = n.to_u64() {
                if k < SMALL {
                    return ((k << 1) | 1) as i64;
                }
            }
        }
        if let Value::Unit = &*v {
            return 0;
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
}

fn err<T>(m: &str) -> wasmtime::Result<T> {
    Err(wasmtime::Error::msg(m.to_string()))
}

fn int_of(v: &Value) -> Option<BigInt> {
    match v {
        Value::Nat(n) => Some(BigInt::from(n.clone())),
        Value::Int(i) => Some(i.clone()),
        _ => None,
    }
}

fn num(i: BigInt) -> Value_ {
    match i.to_biguint() {
        Some(n) => Value::Nat(n).share(),
        None => Value::Int(i).share(),
    }
}

fn bin(op: i32, a: &Value, b: &Value) -> wasmtime::Result<Value_> {
    let (x, y) = match (int_of(a), int_of(b)) {
        (Some(x), Some(y)) => (x, y),
        _ => return err("an arithmetic operation on something but numbers"),
    };
    Ok(match op {
        0 => num(x + y),
        1 => num(x - y),
        2 => num(x * y),
        3 if !y.is_zero() => num(x / y),
        4 if !y.is_zero() => num(x % y),
        _ => return err("a division by zero"),
    })
}

fn rel(op: i32, a: &Value, b: &Value) -> wasmtime::Result<bool> {
    use std::cmp::Ordering::*;
    let ord = match (int_of(a), int_of(b)) {
        (Some(x), Some(y)) => Some(x.cmp(&y)),
        _ => None,
    };
    Ok(match (op, ord) {
        (0, _) => a == b,
        (1, _) => a != b,
        (2, Some(o)) => o == Less,
        (3, Some(o)) => o == Greater,
        (4, Some(o)) => o != Greater,
        (5, Some(o)) => o != Less,
        _ => return err("an ordering of something but numbers"),
    })
}

fn array(v: &Value) -> wasmtime::Result<Vector<Value_>> {
    match v {
        Value::Array(_, vs) => Ok(vs.clone()),
        _ => err("an array operation on something but an array"),
    }
}

fn arr(vs: Vector<Value_>) -> Value_ {
    Value::Array(Mut::Const, vs).share()
}

fn prim(name: &str, arg: &Value) -> wasmtime::Result<Value_> {
    let parts: Vec<Value_> = match arg {
        Value::Tuple(vs) => vs.iter().cloned().collect(),
        _ => vec![arg.clone().share()],
    };
    let nat = |v: &Value_| -> wasmtime::Result<usize> {
        match &**v {
            Value::Nat(n) => n.to_usize().ok_or_else(|| wasmtime::Error::msg("an index past usize")),
            _ => err("an index that is not a Nat"),
        }
    };
    Ok(match name {
        "ArrayPushBack" => {
            let mut a = array(&parts[0])?;
            a.push_back(parts[1].clone());
            arr(a)
        }
        "ArraySplitAt" => {
            let mut l = array(&parts[0])?;
            let i = nat(&parts[1])?;
            if i > l.len() {
                return err("IndexOutOfBounds");
            }
            let r = l.split_off(i);
            Value::Tuple(im_rc::vector![arr(l), arr(r)]).share()
        }
        "ArraySlice" => {
            let mut a = array(&parts[0])?;
            let (lo, hi) = (nat(&parts[1])?, nat(&parts[2])?);
            if lo > hi || hi > a.len() {
                return err("IndexOutOfBounds");
            }
            let _ = a.split_off(hi);
            arr(a.split_off(lo))
        }
        "ArrayConcat" => {
            let mut a = array(&parts[0])?;
            a.append(array(&parts[1])?);
            arr(a)
        }
        "ArraySort" => {
            let a = array(&parts[0])?;
            let mut xs: Vec<(BigInt, Value_)> = vec![];
            for v in a.iter() {
                xs.push((int_of(v).ok_or_else(|| wasmtime::Error::msg("arraySort here sorts numbers only"))?, v.clone()));
            }
            xs.sort_by(|p, q| p.0.cmp(&q.0));
            arr(xs.into_iter().map(|(_, v)| v).collect())
        }
        other => return err(&format!("the primitive {} is not in the compiled runtime yet", other)),
    })
}

/// Compile with wasmtime, link the runtime, and run `main`: its value, as the interpreter would give it.
pub fn main(m: &super::Module) -> Result<Value_, String> {
    let engine = Engine::default();
    let module = WModule::new(&engine, &m.wat).map_err(|e| format!("wasm: {:#}", e))?;
    let mut linker: Linker<Host> = Linker::new(&engine);
    let w = |r: wasmtime::Result<()>| r.map_err(|e| format!("link: {:#}", e));
    w(linker.func_wrap("fumola", "bin", |mut c: Caller<'_, Host>, op: i32, a: i64, b: i64| -> wasmtime::Result<i64> {
        let h = c.data_mut();
        let (x, y) = (h.dec(a), h.dec(b));
        let r = bin(op, &x, &y)?;
        Ok(h.enc(r))
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "rel", |c: Caller<'_, Host>, op: i32, a: i64, b: i64| -> wasmtime::Result<i64> {
        let h = c.data();
        Ok(if rel(op, &h.dec(a), &h.dec(b))? { 3 } else { 1 })
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "tuple", |mut c: Caller<'_, Host>| -> i64 {
        let h = c.data_mut();
        h.vals.push(Value::Tuple(Vector::new()).share());
        ((h.vals.len() - 1) << 1) as i64
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "array", |mut c: Caller<'_, Host>| -> i64 {
        let h = c.data_mut();
        h.vals.push(arr(Vector::new()));
        ((h.vals.len() - 1) << 1) as i64
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "push", |mut c: Caller<'_, Host>, b: i64, v: i64| -> wasmtime::Result<i64> {
        let h = c.data_mut();
        let x = h.dec(v);
        let i = (b >> 1) as usize;
        let next = match &*h.vals[i] {
            Value::Tuple(vs) => {
                let mut vs = vs.clone();
                vs.push_back(x);
                Value::Tuple(vs).share()
            }
            Value::Array(m, vs) => {
                let mut vs = vs.clone();
                vs.push_back(x);
                Value::Array(m.clone(), vs).share()
            }
            _ => return err("a push onto something being built that is not a tuple or an array"),
        };
        h.vals[i] = next;
        Ok(b)
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "finish", |_c: Caller<'_, Host>, b: i64| -> i64 { b }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "proj", |mut c: Caller<'_, Host>, t: i64, k: i32| -> wasmtime::Result<i64> {
        let h = c.data_mut();
        let v = h.dec(t);
        let x = match &*v {
            Value::Tuple(vs) => vs.get(k as usize).cloned().ok_or_else(|| wasmtime::Error::msg("a projection past the tuple"))?,
            _ => return err("a projection of something but a tuple"),
        };
        Ok(h.enc(x))
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "index", |mut c: Caller<'_, Host>, a: i64, i: i64| -> wasmtime::Result<i64> {
        let h = c.data_mut();
        let (v, k) = (h.dec(a), h.dec(i));
        let k = match &*k {
            Value::Nat(n) => n.to_usize().unwrap_or(usize::MAX),
            _ => return err("an index that is not a Nat"),
        };
        let x = match &*v {
            Value::Array(_, vs) => vs.get(k).cloned().ok_or_else(|| wasmtime::Error::msg("IndexOutOfBounds"))?,
            _ => return err("an index into something but an array"),
        };
        Ok(h.enc(x))
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "size", |mut c: Caller<'_, Host>, a: i64| -> wasmtime::Result<i64> {
        let h = c.data_mut();
        let v = h.dec(a);
        let n = match &*v {
            Value::Array(_, vs) => vs.len(),
            _ => return err("size of something but an array"),
        };
        Ok(h.enc(Value::Nat(BigUint::from(n)).share()))
    }).map(|_| ()))?;
    w(linker.func_wrap("fumola", "prim", |mut c: Caller<'_, Host>, id: i32, a: i64| -> wasmtime::Result<i64> {
        let h = c.data_mut();
        let name = h.prims[id as usize].clone();
        let v = h.dec(a);
        let r = prim(&name, &v)?;
        Ok(h.enc(r))
    }).map(|_| ()))?;
    let mut store = Store::new(&engine, Host { vals: vec![Value::Unit.share()], prims: m.prims.clone() });
    let inst = linker.instantiate(&mut store, &module).map_err(|e| format!("instance: {:#}", e))?;
    let f = inst.get_typed_func::<(), i64>(&mut store, "main").map_err(|e| e.to_string())?;
    let w = f.call(&mut store, ()).map_err(|e| format!("trap: {:#}", e))?;
    Ok(store.data().dec(w))
}
