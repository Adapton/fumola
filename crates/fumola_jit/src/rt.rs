//! The runtime's arithmetic, comparisons and array primitives as compiled code calls them, free of wasmtime, so the
//! same code runs natively (behind wasmtime's host imports) and inside the runtime compiled to Wasm (^ticket(1005)).
use fumola_semantics::value::{Value, Value_};
use fumola_syntax::ast::Mut;
use fumola_syntax::shared::Share;
use im_rc::Vector;
use num_bigint::{BigInt, BigUint};
use num_traits::{ToPrimitive, Zero};

pub type Result<T> = anyhow::Result<T>;
pub(crate) const SMALL: u64 = 1 << 62;

pub fn err<T>(m: &str) -> anyhow::Result<T> {
    Err(anyhow::Error::msg(m.to_string()))
}

pub(crate) fn int_of(v: &Value) -> Option<BigInt> {
    match v {
        Value::Nat(n) => Some(BigInt::from(n.clone())),
        Value::Int(i) => Some(i.clone()),
        _ => None,
    }
}

pub(crate) fn num(i: BigInt) -> Value_ {
    match i.to_biguint() {
        Some(n) => Value::Nat(n).share(),
        None => Value::Int(i).share(),
    }
}

pub(crate) fn bin(op: i32, a: &Value, b: &Value) -> anyhow::Result<Value_> {
    let (x, y) = match (int_of(a), int_of(b)) {
        (Some(x), Some(y)) => (x, y),
        // (^ticket(1007): mergeSort's example pairs, whose scenes add floats, stopped here) anything but whole numbers:
        // the interpreter's own operation, so compiled code answers as it does (floats, text, and its errors)
        _ => return general_bin(op, a, b),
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

/// The interpreter's arithmetic (vm_ops::binop), for operands compiled code does not do itself; the op codes are the
/// compiler's: Add, Sub, Mul, Div, Mod
fn general_bin(op: i32, a: &Value, b: &Value) -> anyhow::Result<Value_> {
    use fumola_syntax::ast::BinOp;
    let o = match op {
        0 => BinOp::Add,
        1 => BinOp::Sub,
        2 => BinOp::Mul,
        3 => BinOp::Div,
        4 => BinOp::Mod,
        _ => return err("an arithmetic operation the compiler does not name"),
    };
    match fumola_semantics::vm_ops::binop(&None, o, a.clone().share(), b.clone().share()) {
        Ok(v) => Ok(v.share()),
        Err(i) => Err(anyhow::Error::msg(format!("{:?}", i))),
    }
}

/// The interpreter's comparison (vm_ops::relop), as general_bin; the op codes: Eq, Neq, Lt, Gt, Le, Ge
fn general_rel(op: i32, a: &Value, b: &Value) -> anyhow::Result<bool> {
    use fumola_syntax::ast::RelOp;
    let o = match op {
        0 => RelOp::Eq,
        1 => RelOp::Neq,
        2 => RelOp::Lt,
        3 => RelOp::Gt,
        4 => RelOp::Le,
        5 => RelOp::Ge,
        _ => return err("a comparison the compiler does not name"),
    };
    match fumola_semantics::vm_ops::relop(&None, o, a.clone().share(), b.clone().share()) {
        Ok(Value::Bool(t)) => Ok(t),
        Ok(_) => err("a comparison that answered something but a Bool"),
        Err(i) => Err(anyhow::Error::msg(format!("{:?}", i))),
    }
}

pub(crate) fn rel(op: i32, a: &Value, b: &Value) -> anyhow::Result<bool> {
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
        // anything else ordered (floats, text): the interpreter's comparison
        _ => return general_rel(op, a, b),
    })
}

pub(crate) fn array(v: &Value) -> anyhow::Result<fumola_semantics::arr::Arr> {
    match v {
        Value::Array(_, vs) => Ok(vs.clone()),
        _ => err("an array operation on something but an array"),
    }
}

pub(crate) fn arr(vs: fumola_semantics::arr::Arr) -> Value_ {
    Value::Array(Mut::Const, vs).share()
}

pub(crate) fn prim(name: &str, arg: &Value) -> anyhow::Result<Value_> {
    let parts: Vec<Value_> = match arg {
        Value::Tuple(vs) => vs.iter().cloned().collect(),
        _ => vec![arg.clone().share()],
    };
    prim_parts(name, &parts)
}

pub(crate) fn prim_parts(name: &str, parts: &[Value_]) -> anyhow::Result<Value_> {
    let nat = |v: &Value_| -> anyhow::Result<usize> {
        match &**v {
            Value::Nat(n) => n
                .to_usize()
                .ok_or_else(|| anyhow::Error::msg("an index past usize")),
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
            Value::Tuple(fumola_semantics::tup![arr(l), arr(r)]).share()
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
                xs.push((
                    int_of(v)
                        .ok_or_else(|| anyhow::Error::msg("arraySort here sorts numbers only"))?,
                    v.clone(),
                ));
            }
            xs.sort_by(|p, q| p.0.cmp(&q.0));
            arr(xs.into_iter().map(|(_, v)| v).collect())
        }
        "ClockMicros" => Value::Nat(BigUint::from(0u32)).share(), // (replaced in the import, which has the clock)
        "RssKb" => Value::Nat(BigUint::from(0u32)).share(), // (replaced in the import, which reads the host's memory)
        "CoreSizes" => {
            return err(
                "coreSizes measures the interpreter's Core; run it interpreted (FUMOLA_JIT=0)",
            );
        }
        "NatToFloat" => match &*parts[0] {
            Value::Nat(n) => Value::Float(n.to_f64().unwrap_or(f64::INFINITY).into()).share(),
            _ => return err("natToFloat of something but a Nat"),
        },
        "FloatToNat" => match &*parts[0] {
            Value::Float(f) => {
                let x = f.0.floor();
                Value::Nat(if x.is_finite() && x > 0.0 {
                    BigUint::from(x as u64)
                } else {
                    BigUint::from(0u32)
                })
                .share()
            }
            _ => return err("floatToNat of something but a Float"),
        },
        "PerfMode" => Value::Bool(false).share(), // (replaced in the import, which reads the host's environment)
        other => {
            return err(&format!(
                "the primitive {} is not in the compiled runtime yet",
                other
            ));
        }
    })
}
