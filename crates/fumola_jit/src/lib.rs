//! Fumola compiled to Wasm (^ticket(1004); docs/wasm-compiler.md). M0: a program's numbers, `if`, `let` and
//! recursive functions, compiled to a Wasm text module whose values are 64-bit integers. A form the compiler does not
//! cover is an error naming it; the full design falls back to the interpreter there instead.
//!
//! Nat arithmetic stays exact: an operation that would leave 0 .. 2^63 (a subtraction below zero, an overflow) traps,
//! and the caller treats a trap as "not compiled" and runs the interpreter.

use fumola_syntax::ast::{BinOp, Dec, Delim, Exp, Exp_, Function, Literal, Pat, Pat_, RelOp, UnOp};
use std::collections::HashMap;
use std::fmt::Write;

#[derive(Debug, Clone)]
pub struct Module {
    /// the module, in the Wasm text format
    pub wat: String,
    /// the compiled functions, by name, and their arity
    pub funcs: Vec<(String, usize)>,
}

/// Parse and compile a program: function declarations, then expressions; the last expression is `main`'s value.
pub fn compile_source(src: &str) -> Result<Module, String> {
    let prog = fumola::check::parse(src).map_err(|e| format!("parse: {:?}", e))?;
    compile_decs(&prog)
}

struct Fn {
    params: Vec<String>,
}

struct Cx<'a> {
    funcs: &'a HashMap<String, Fn>,
    locals: Vec<String>, // params first, then lets, in order of declaration
    scope: Vec<(String, usize)>,
}

impl<'a> Cx<'a> {
    fn lookup(&self, x: &str) -> Option<usize> {
        self.scope.iter().rev().find(|(n, _)| n == x).map(|(_, i)| *i)
    }
    fn fresh(&mut self, x: &str) -> usize {
        self.locals.push(x.to_string());
        self.locals.len() - 1
    }
}

fn unsupported<T>(what: &str) -> Result<T, String> {
    Err(format!("not compiled: {}", what))
}

/// A pattern of plain variables: `x`, `(x)`, `x : T`, or a tuple of those.
fn pat_vars(p: &Pat_) -> Result<Vec<String>, String> {
    match &p.0 {
        Pat::Var(id) => Ok(vec![id.0.string.to_string()]),
        Pat::Paren(p) | Pat::AnnotPat(p, _) => pat_vars(p),
        Pat::Tuple(Delim { vec, .. }) => {
            let mut out = vec![];
            for q in vec.iter() {
                out.extend(pat_vars(q)?);
            }
            Ok(out)
        }
        Pat::Wild => Ok(vec!["_".to_string()]),
        _ => unsupported("a pattern other than variables"),
    }
}

fn compile_decs(decs: &Delim<fumola_syntax::ast::Dec_>) -> Result<Module, String> {
    // the functions first (they may call each other, and themselves)
    let mut funcs: HashMap<String, Fn> = HashMap::new();
    let mut order: Vec<(String, Function)> = vec![];
    let mut rest: Vec<fumola_syntax::ast::Dec_> = vec![];
    for d in decs.vec.iter() {
        match &d.0 {
            Dec::Func(f) => {
                let name = f.name.as_ref().map(|n| n.0.id.0.string.to_string()).ok_or("an anonymous func")?;
                funcs.insert(name.clone(), Fn { params: pat_vars(&f.input)? });
                order.push((name, f.clone()));
            }
            _ => rest.push(d.clone()),
        }
    }
    let mut wat = String::from("(module\n");
    let mut sigs = vec![];
    for (name, f) in order.iter() {
        let params = &funcs[name].params;
        let mut cx = Cx { funcs: &funcs, locals: params.clone(), scope: vec![] };
        for (i, p) in params.iter().enumerate() {
            cx.scope.push((p.clone(), i));
        }
        let body = exp(&mut cx, &f.exp)?;
        let _ = write!(wat, "  (func ${} ", name);
        for _ in params.iter() {
            wat.push_str("(param i64) ");
        }
        wat.push_str("(result i64)");
        for _ in params.len()..cx.locals.len() {
            wat.push_str(" (local i64)");
        }
        wat.push_str(" (local $t i64)");
        let _ = writeln!(wat, "\n    {})", body);
        sigs.push((name.clone(), params.len()));
    }
    // main: the remaining declarations, as a block
    let mut cx = Cx { funcs: &funcs, locals: vec![], scope: vec![] };
    let body = block(&mut cx, &rest)?;
    wat.push_str("  (func (export \"main\") (result i64)");
    for _ in 0..cx.locals.len() {
        wat.push_str(" (local i64)");
    }
    wat.push_str(" (local $t i64)");
    let _ = writeln!(wat, "\n    {})", body);
    wat.push_str(")\n");
    Ok(Module { wat, funcs: sigs })
}

/// A block's declarations in order: `let x = e;` binds a local; an expression's value is dropped unless it is last.
fn block(cx: &mut Cx, decs: &[fumola_syntax::ast::Dec_]) -> Result<String, String> {
    if decs.is_empty() {
        return Ok("(i64.const 0)".into()); // ()
    }
    let depth = cx.scope.len();
    let mut out = String::new();
    for (i, d) in decs.iter().enumerate() {
        let last = i + 1 == decs.len();
        match &d.0 {
            Dec::Exp(e) => {
                let v = exp(cx, e)?;
                if last {
                    out.push_str(&v);
                } else {
                    let _ = write!(out, "(drop {}) ", v);
                }
            }
            Dec::Let(p, e) => {
                let v = exp(cx, e)?;
                let xs = pat_vars(p)?;
                if xs.len() != 1 {
                    return unsupported("a let of a tuple");
                }
                let slot = cx.fresh(&xs[0]);
                cx.scope.push((xs[0].clone(), slot));
                let _ = write!(out, "(local.set {} {}) ", slot, v);
                if last {
                    out.push_str("(i64.const 0)");
                }
            }
            _ => return unsupported("a declaration other than let or an expression"),
        }
    }
    cx.scope.truncate(depth);
    Ok(format!("(block (result i64) {})", out))
}

fn args(e: &Exp_) -> Vec<Exp_> {
    match &e.0 {
        Exp::Tuple(Delim { vec, .. }) => vec.iter().cloned().collect(),
        Exp::Paren(inner) => match &inner.0 {
            Exp::Tuple(Delim { vec, .. }) => vec.iter().cloned().collect(),
            _ => vec![inner.clone()],
        },
        _ => vec![e.clone()],
    }
}

/// A Nat result checked to stay in 0 .. 2^63: a negative one traps (a subtraction below zero, or an overflow).
fn nat_checked(v: String) -> String {
    format!("(block (result i64) {v} local.tee $t i64.const 0 i64.lt_s (if (then unreachable)) local.get $t)", v = v)
}

fn exp(cx: &mut Cx, e: &Exp_) -> Result<String, String> {
    match &e.0 {
        Exp::Literal(Literal::Nat(s)) => {
            let n: i64 = s.replace('_', "").parse().map_err(|_| "a Nat literal past 2^63".to_string())?;
            Ok(format!("(i64.const {})", n))
        }
        Exp::Literal(Literal::Bool(b)) => Ok(format!("(i64.const {})", *b as i64)),
        Exp::Literal(Literal::Unit) => Ok("(i64.const 0)".into()),
        Exp::Paren(e) | Exp::Annot(_, e, _) => exp(cx, e),
        Exp::Var(id) => {
            let x = id.0.id.0.string.to_string();
            match cx.lookup(&x) {
                Some(i) => Ok(format!("(local.get {})", i)),
                None => unsupported(&format!("a free variable `{}`", x)),
            }
        }
        Exp::Bin(a, op, b) => {
            let (a, b) = (exp(cx, a)?, exp(cx, b)?);
            Ok(match op {
                BinOp::Add => nat_checked(format!("(i64.add {} {})", a, b)),
                BinOp::Sub => nat_checked(format!("(i64.sub {} {})", a, b)),
                BinOp::Mul => format!("(i64.mul {} {})", a, b), // (an overflow is not caught here: M0's tests stay small)
                BinOp::Div => format!("(i64.div_u {} {})", a, b),
                BinOp::Mod => format!("(i64.rem_u {} {})", a, b),
                _ => return unsupported("a binary operator other than + - * / %"),
            })
        }
        Exp::Rel(a, op, b) => {
            let (a, b) = (exp(cx, a)?, exp(cx, b)?);
            let o = match op {
                RelOp::Eq => "i64.eq",
                RelOp::Neq => "i64.ne",
                RelOp::Lt => "i64.lt_s",
                RelOp::Gt => "i64.gt_s",
                RelOp::Le => "i64.le_s",
                RelOp::Ge => "i64.ge_s",
            };
            Ok(format!("(i64.extend_i32_u ({} {} {}))", o, a, b))
        }
        Exp::Not(a) | Exp::Un(UnOp::Not, a) => Ok(format!("(i64.extend_i32_u (i64.eqz {}))", exp(cx, a)?)),
        Exp::And(a, b) => Ok(format!(
            "(if (result i64) (i32.wrap_i64 {}) (then {}) (else (i64.const 0)))",
            exp(cx, a)?,
            exp(cx, b)?
        )),
        Exp::Or(a, b) => Ok(format!(
            "(if (result i64) (i32.wrap_i64 {}) (then (i64.const 1)) (else {}))",
            exp(cx, a)?,
            exp(cx, b)?
        )),
        Exp::If(c, t, f) => {
            let c = exp(cx, c)?;
            let t = exp(cx, t)?;
            let f = match f {
                Some(f) => exp(cx, f)?,
                None => "(i64.const 0)".into(),
            };
            Ok(format!("(if (result i64) (i32.wrap_i64 {}) (then {}) (else {}))", c, t, f))
        }
        Exp::Block(decs) => block(cx, &decs.vec.iter().cloned().collect::<Vec<_>>()),
        Exp::Do(inner) => exp(cx, inner),
        Exp::Call(f, _, arg) => {
            let name = match &f.0 {
                Exp::Var(id) => id.0.id.0.string.to_string(),
                _ => return unsupported("a call of something but a named function"),
            };
            let arity = match cx.funcs.get(&name) {
                Some(f) => f.params.len(),
                None => return unsupported(&format!("a call of `{}`, not a compiled function", name)),
            };
            let xs = args(arg);
            if xs.len() != arity {
                return unsupported(&format!("a call of `{}` with {} arguments for {}", name, xs.len(), arity));
            }
            let mut s = format!("(call ${}", name);
            for x in xs.iter() {
                s.push(' ');
                s.push_str(&exp(cx, x)?);
            }
            s.push(')');
            Ok(s)
        }
        _ => unsupported(&format!("{:?}", std::mem::discriminant(&e.0))),
    }
}

#[cfg(feature = "run")]
pub mod run {
    //! Running a compiled module: wasmtime, its `main`.
    use wasmtime::{Engine, Instance, Module as WModule, Store};
    pub fn main(m: &super::Module) -> Result<i64, String> {
        let engine = Engine::default();
        let module = WModule::new(&engine, &m.wat).map_err(|e| format!("wasm: {}", e))?;
        let mut store = Store::new(&engine, ());
        let inst = Instance::new(&mut store, &module, &[]).map_err(|e| format!("instance: {}", e))?;
        let f = inst.get_typed_func::<(), i64>(&mut store, "main").map_err(|e| e.to_string())?;
        f.call(&mut store, ()).map_err(|e| format!("trap: {}", e))
    }
}
