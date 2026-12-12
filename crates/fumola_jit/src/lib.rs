//! Fumola compiled to Wasm (^ticket(1004); docs/wasm-compiler.md).
//!
//! **Values are tagged 64-bit words.** An odd word is a small Nat, `n << 1 | 1`, for n < 2^62. An even word is a
//! handle, `index << 1`, to a value the runtime keeps (index 0 is `()`). Bools are the small Nats 0 and 1. So
//! arithmetic on small numbers runs in Wasm, and the rest goes to the runtime: tuples, arrays, the array primitives,
//! big numbers, `==` on structures.
//!
//! **M0:** numbers, `if`, `let`, recursive functions. **M1:** tuples, arrays, `a[i]`, `a.size()`, projections,
//! `let (x, y) = e`, and `prim "..."` calls. A form not covered is an error naming it; the full design runs the
//! interpreter there instead.

use fumola_syntax::ast::{BinOp, Dec, Dec_, Delim, Exp, Exp_, Function, Literal, Pat, Pat_, ProjIndex, RelOp, UnOp};
use std::collections::HashMap;
use std::fmt::Write;

#[derive(Debug, Clone)]
pub struct Module {
    /// the module, in the Wasm text format
    pub wat: String,
    /// the compiled functions, by name, and their arity
    pub funcs: Vec<(String, usize)>,
    /// the primitives the module calls, by the index it passes for each
    pub prims: Vec<String>,
    /// (M2) the quoted names the module makes symbols of, by index
    pub names: Vec<String>,
    /// (M2) each `thunk { e }`: its body, as the interpreter would hold it, and the variables it closes over, in the
    /// order the compiled function `thunk_k` takes them
    pub thunks: Vec<(Exp_, Vec<String>)>,
}

/// Parse and compile a program: function declarations, then the rest; the last expression is `main`'s value.
pub fn compile_source(src: &str) -> Result<Module, String> {
    let prog = fumola::check::parse(src).map_err(|e| format!("parse: {:?}", e))?;
    compile_decs(&prog)
}

struct Fn {
    params: Vec<String>,
}

struct Cx<'a> {
    funcs: &'a HashMap<String, Fn>,
    prims: &'a mut Vec<String>,
    g: &'a mut Graph,
    locals: usize,
    scope: Vec<(String, usize)>,
}

/// (M2) what compiling the graph's forms adds: quoted names, and each thunk's body compiled as its own function
#[derive(Default)]
struct Graph {
    names: Vec<String>,
    thunks: Vec<(Exp_, Vec<String>)>,
    funcs: String,
}

impl<'a> Cx<'a> {
    fn lookup(&self, x: &str) -> Option<usize> {
        self.scope.iter().rev().find(|(n, _)| n == x).map(|(_, i)| *i)
    }
    fn fresh(&mut self) -> usize {
        self.locals += 1;
        self.locals - 1
    }
    fn prim(&mut self, name: &str) -> usize {
        match self.prims.iter().position(|p| p == name) {
            Some(i) => i,
            None => {
                self.prims.push(name.to_string());
                self.prims.len() - 1
            }
        }
    }
}

fn unsupported<T>(what: &str) -> Result<T, String> {
    Err(format!("not compiled: {}", what))
}

fn tag(n: i64) -> String {
    format!("(i64.const {})", (n << 1) | 1)
}

/// A pattern of plain variables: `x`, `(x)`, `x : T`, `_`, or a tuple of those.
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

/// The runtime's functions, which compiled code imports.
const IMPORTS: &str = r#"  (import "fumola" "bin" (func $h_bin (param i32 i64 i64) (result i64)))
  (import "fumola" "rel" (func $h_rel (param i32 i64 i64) (result i64)))
  (import "fumola" "tuple" (func $h_tuple (result i64)))
  (import "fumola" "array" (func $h_array (result i64)))
  (import "fumola" "push" (func $h_push (param i64 i64) (result i64)))
  (import "fumola" "finish" (func $h_finish (param i64) (result i64)))
  (import "fumola" "proj" (func $h_proj (param i64 i32) (result i64)))
  (import "fumola" "index" (func $h_index (param i64 i64) (result i64)))
  (import "fumola" "size" (func $h_size (param i64) (result i64)))
  (import "fumola" "prim" (func $h_prim (param i32 i64) (result i64)))
  (import "fumola" "prim2" (func $h_prim2 (param i32 i64 i64) (result i64)))
  (import "fumola" "prim3" (func $h_prim3 (param i32 i64 i64 i64) (result i64)))
  (import "fumola" "sym" (func $h_sym (param i32) (result i64)))
  (import "fumola" "symcall" (func $h_symcall (param i64 i64) (result i64)))
  (import "fumola" "put" (func $h_put (param i64 i64) (result i64)))
  (import "fumola" "get" (func $h_get (param i64) (result i64)))
  (import "fumola" "force" (func $h_force (param i64) (result i64)))
  (import "fumola" "thunk" (func $h_thunk (param i32 i64) (result i64)))
"#;

/// Arithmetic and comparison, inline on two small Nats, else the runtime's: a result out of 0 .. 2^62 goes to the
/// runtime too, which keeps Nat exact (big numbers, and Int below zero).
const ARITH: &str = r#"  (func $small2 (param $a i64) (param $b i64) (result i32)
    (i32.wrap_i64 (i64.and (i64.and (local.get $a) (local.get $b)) (i64.const 1))))
  (func $fits (param $n i64) (result i32)
    (i32.and (i64.ge_s (local.get $n) (i64.const 0)) (i64.lt_s (local.get $n) (i64.const 0x3fffffffffffffff))))
  (func $add (param $a i64) (param $b i64) (result i64) (local $n i64)
    (if (result i64) (call $small2 (local.get $a) (local.get $b))
      (then (local.set $n (i64.add (i64.shr_s (local.get $a) (i64.const 1)) (i64.shr_s (local.get $b) (i64.const 1))))
            (if (result i64) (call $fits (local.get $n))
              (then (i64.or (i64.shl (local.get $n) (i64.const 1)) (i64.const 1)))
              (else (call $h_bin (i32.const 0) (local.get $a) (local.get $b)))))
      (else (call $h_bin (i32.const 0) (local.get $a) (local.get $b)))))
  (func $sub (param $a i64) (param $b i64) (result i64) (local $n i64)
    (if (result i64) (call $small2 (local.get $a) (local.get $b))
      (then (local.set $n (i64.sub (i64.shr_s (local.get $a) (i64.const 1)) (i64.shr_s (local.get $b) (i64.const 1))))
            (if (result i64) (call $fits (local.get $n))
              (then (i64.or (i64.shl (local.get $n) (i64.const 1)) (i64.const 1)))
              (else (call $h_bin (i32.const 1) (local.get $a) (local.get $b)))))
      (else (call $h_bin (i32.const 1) (local.get $a) (local.get $b)))))
  (func $mul (param $a i64) (param $b i64) (result i64) (local $x i64) (local $y i64)
    (local.set $x (i64.shr_s (local.get $a) (i64.const 1)))
    (local.set $y (i64.shr_s (local.get $b) (i64.const 1)))
    (if (result i64) (i32.and (call $small2 (local.get $a) (local.get $b))
                              (i32.and (i64.lt_u (local.get $x) (i64.const 0x7fffffff)) (i64.lt_u (local.get $y) (i64.const 0x7fffffff))))
      (then (i64.or (i64.shl (i64.mul (local.get $x) (local.get $y)) (i64.const 1)) (i64.const 1)))
      (else (call $h_bin (i32.const 2) (local.get $a) (local.get $b)))))
  (func $div (param $a i64) (param $b i64) (result i64)
    (if (result i64) (i32.and (call $small2 (local.get $a) (local.get $b)) (i64.ne (local.get $b) (i64.const 1)))
      (then (i64.or (i64.shl (i64.div_u (i64.shr_s (local.get $a) (i64.const 1)) (i64.shr_s (local.get $b) (i64.const 1))) (i64.const 1)) (i64.const 1)))
      (else (call $h_bin (i32.const 3) (local.get $a) (local.get $b)))))
  (func $mod (param $a i64) (param $b i64) (result i64)
    (if (result i64) (i32.and (call $small2 (local.get $a) (local.get $b)) (i64.ne (local.get $b) (i64.const 1)))
      (then (i64.or (i64.shl (i64.rem_u (i64.shr_s (local.get $a) (i64.const 1)) (i64.shr_s (local.get $b) (i64.const 1))) (i64.const 1)) (i64.const 1)))
      (else (call $h_bin (i32.const 4) (local.get $a) (local.get $b)))))
  (func $bool (param $c i32) (result i64) (i64.or (i64.shl (i64.extend_i32_u (local.get $c)) (i64.const 1)) (i64.const 1)))
  (func $truthy (param $v i64) (result i32) (i64.eq (local.get $v) (i64.const 3)))
"#;

fn rel_fn(op: &RelOp) -> (&'static str, i32) {
    match op {
        RelOp::Eq => ("i64.eq", 0),
        RelOp::Neq => ("i64.ne", 1),
        RelOp::Lt => ("i64.lt_s", 2),
        RelOp::Gt => ("i64.gt_s", 3),
        RelOp::Le => ("i64.le_s", 4),
        RelOp::Ge => ("i64.ge_s", 5),
    }
}

fn compile_decs(decs: &Delim<Dec_>) -> Result<Module, String> {
    let mut funcs: HashMap<String, Fn> = HashMap::new();
    let mut order: Vec<(String, Function)> = vec![];
    let mut rest: Vec<Dec_> = vec![];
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
    let mut prims: Vec<String> = vec![];
    let mut graph = Graph::default();
    let mut body_wat = String::new();
    let mut sigs = vec![];
    for (name, f) in order.iter() {
        let params = funcs[name].params.clone();
        let mut cx = Cx { funcs: &funcs, prims: &mut prims, g: &mut graph, locals: params.len(), scope: vec![] };
        for (i, p) in params.iter().enumerate() {
            cx.scope.push((p.clone(), i));
        }
        let body = exp_tail(&mut cx, &f.exp)?;
        let _ = write!(body_wat, "  (func ${} ", name);
        for _ in params.iter() {
            body_wat.push_str("(param i64) ");
        }
        body_wat.push_str("(result i64)");
        for _ in params.len()..cx.locals {
            body_wat.push_str(" (local i64)");
        }
        body_wat.push_str(" (local $la i64) (local $ra i64)");
        let _ = writeln!(body_wat, "\n    {})", body);
        sigs.push((name.clone(), params.len()));
    }
    let mut cx = Cx { funcs: &funcs, prims: &mut prims, g: &mut graph, locals: 0, scope: vec![] };
    let body = block(&mut cx, &rest)?;
    body_wat.push_str("  (func (export \"main\") (result i64)");
    for _ in 0..cx.locals {
        body_wat.push_str(" (local i64)");
    }
    body_wat.push_str(" (local $la i64) (local $ra i64)");
    let _ = writeln!(body_wat, "\n    {})", body);
    let wat = format!("(module\n{}{}{}{})\n", IMPORTS, ARITH, body_wat, graph.funcs);
    Ok(Module { wat, funcs: sigs, prims, names: graph.names, thunks: graph.thunks })
}

/// A block's declarations in order: `let p = e;` binds locals; an expression's value is dropped unless it is last.
fn block(cx: &mut Cx, decs: &[Dec_]) -> Result<String, String> {
    if decs.is_empty() {
        return Ok("(i64.const 0)".into());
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
                let is_tuple = !matches!(strip_pat(p), Pat::Var(_) | Pat::Wild);
                if !is_tuple {
                    let slot = cx.fresh();
                    let _ = write!(out, "(local.set {} {}) ", slot, v);
                    cx.scope.push((xs[0].clone(), slot));
                } else {
                    // let (x, y) = e: the tuple in a local, each component projected from it
                    let tup = cx.fresh();
                    let _ = write!(out, "(local.set {} {}) ", tup, v);
                    for (k, x) in xs.iter().enumerate() {
                        let slot = cx.fresh();
                        let _ = write!(out, "(local.set {} (call $h_proj (local.get {}) (i32.const {}))) ", slot, tup, k);
                        cx.scope.push((x.clone(), slot));
                    }
                }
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

fn strip_pat(p: &Pat_) -> &Pat {
    match &p.0 {
        Pat::Paren(q) | Pat::AnnotPat(q, _) => strip_pat(q),
        other => other,
    }
}

fn strip(e: &Exp_) -> &Exp {
    match &e.0 {
        Exp::Paren(f) | Exp::Annot(_, f, _) => strip(f),
        other => other,
    }
}

fn args(e: &Exp_) -> Vec<Exp_> {
    match strip(e) {
        Exp::Tuple(Delim { vec, .. }) => vec.iter().cloned().collect(),
        _ => vec![e.clone()],
    }
}

/// A tuple or an array made in the runtime, its elements pushed in order.
fn build(cx: &mut Cx, start: &str, xs: &[Exp_]) -> Result<String, String> {
    let mut s = format!("(call {})", start);
    for x in xs.iter() {
        s = format!("(call $h_push {} {})", s, exp(cx, x)?);
    }
    Ok(format!("(call $h_finish {})", s))
}

/// An expression in tail position: a call of a compiled function there is a Wasm tail call (`return_call`), so a
/// recursion per element (mergeInto's) runs in constant stack. The rest is as `exp`.
fn exp_tail(cx: &mut Cx, e: &Exp_) -> Result<String, String> {
    match &e.0 {
        Exp::Paren(f) | Exp::Annot(_, f, _) | Exp::Do(f) => exp_tail(cx, f),
        Exp::If(c, t, f) => {
            let c = exp(cx, c)?;
            let t = exp_tail(cx, t)?;
            let f = match f {
                Some(f) => exp_tail(cx, f)?,
                None => "(i64.const 0)".into(),
            };
            Ok(format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", c, t, f))
        }
        Exp::Block(decs) if !decs.vec.is_empty() => {
            let ds: Vec<Dec_> = decs.vec.iter().cloned().collect();
            let (init, last) = ds.split_at(ds.len() - 1);
            match &last[0].0 {
                Dec::Exp(x) => {
                    // the block's lets, then its last expression in tail position
                    let depth = cx.scope.len();
                    let pre = block_lets(cx, init)?;
                    let tail = exp_tail(cx, x)?;
                    cx.scope.truncate(depth);
                    Ok(format!("(block (result i64) {} {})", pre, tail))
                }
                _ => exp(cx, e),
            }
        }
        Exp::Call(f, _, arg) => match strip(f) {
            Exp::Var(id) if cx.funcs.contains_key(id.0.id.0.string.as_str()) => {
                let s = exp(cx, e)?;
                Ok(s.replacen("(call $", "(return_call $", 1))
            }
            _ => exp(cx, e),
        },
        _ => exp(cx, e),
    }
}

/// A block's declarations but its last, each run for its effect or its bindings.
fn block_lets(cx: &mut Cx, decs: &[Dec_]) -> Result<String, String> {
    let mut out = String::new();
    for d in decs.iter() {
        match &d.0 {
            Dec::Exp(e) => {
                let v = exp(cx, e)?;
                let _ = write!(out, "(drop {}) ", v);
            }
            Dec::Let(p, e) => {
                let v = exp(cx, e)?;
                let xs = pat_vars(p)?;
                if matches!(strip_pat(p), Pat::Var(_) | Pat::Wild) {
                    let slot = cx.fresh();
                    let _ = write!(out, "(local.set {} {}) ", slot, v);
                    cx.scope.push((xs[0].clone(), slot));
                } else {
                    let tup = cx.fresh();
                    let _ = write!(out, "(local.set {} {}) ", tup, v);
                    for (k, x) in xs.iter().enumerate() {
                        let slot = cx.fresh();
                        let _ = write!(out, "(local.set {} (call $h_proj (local.get {}) (i32.const {}))) ", slot, tup, k);
                        cx.scope.push((x.clone(), slot));
                    }
                }
            }
            _ => return unsupported("a declaration other than let or an expression"),
        }
    }
    Ok(out)
}

fn exp(cx: &mut Cx, e: &Exp_) -> Result<String, String> {
    match &e.0 {
        Exp::Literal(Literal::Nat(s)) => {
            let n: i64 = s.replace('_', "").parse().map_err(|_| "a Nat literal past 2^62".to_string())?;
            if n >= (1i64 << 62) {
                return unsupported("a Nat literal past 2^62");
            }
            Ok(tag(n))
        }
        Exp::Literal(Literal::Bool(b)) => Ok(tag(*b as i64)),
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
            let f = match op {
                BinOp::Add => "$add",
                BinOp::Sub => "$sub",
                BinOp::Mul => "$mul",
                BinOp::Div => "$div",
                BinOp::Mod => "$mod",
                _ => return unsupported("a binary operator other than + - * / %"),
            };
            Ok(format!("(call {} {} {})", f, a, b))
        }
        Exp::Rel(a, op, b) => {
            let (a, b) = (exp(cx, a)?, exp(cx, b)?);
            let (o, k) = rel_fn(op);
            // inline on two small Nats (the tag keeps their order), else the runtime's comparison
            Ok(format!(
                "(block (result i64) {a} {b} (local.set $ra) (local.set $la) \
                 (if (result i64) (call $small2 (local.get $la) (local.get $ra)) \
                   (then (call $bool ({o} (local.get $la) (local.get $ra)))) \
                   (else (call $h_rel (i32.const {k}) (local.get $la) (local.get $ra)))))",
                a = a,
                b = b,
                o = o,
                k = k
            ))
        }
        Exp::Not(a) | Exp::Un(UnOp::Not, a) => Ok(format!("(i64.xor {} (i64.const 2))", exp(cx, a)?)),
        Exp::And(a, b) => Ok(format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", exp(cx, a)?, exp(cx, b)?, tag(0))),
        Exp::Or(a, b) => Ok(format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", exp(cx, a)?, tag(1), exp(cx, b)?)),
        Exp::If(c, t, f) => {
            let c = exp(cx, c)?;
            let t = exp(cx, t)?;
            let f = match f {
                Some(f) => exp(cx, f)?,
                None => "(i64.const 0)".into(),
            };
            Ok(format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", c, t, f))
        }
        Exp::Block(decs) => block(cx, &decs.vec.iter().cloned().collect::<Vec<_>>()),
        Exp::Do(inner) => exp(cx, inner),
        Exp::Tuple(Delim { vec, .. }) => {
            let xs: Vec<Exp_> = vec.iter().cloned().collect();
            if xs.is_empty() {
                return Ok("(i64.const 0)".into());
            }
            build(cx, "$h_tuple", &xs)
        }
        Exp::Array(_, Delim { vec, .. }) => {
            let xs: Vec<Exp_> = vec.iter().cloned().collect();
            build(cx, "$h_array", &xs)
        }
        Exp::Index(a, i) => Ok(format!("(call $h_index {} {})", exp(cx, a)?, exp(cx, i)?)),
        Exp::Proj(t, ProjIndex::Usize(k)) => Ok(format!("(call $h_proj {} (i32.const {}))", exp(cx, t)?, k)),
        // (M2) the graph's forms, each through the runtime's engine
        Exp::QuotedAst(fumola_syntax::ast::QuotedAst::Id_(id)) => {
            let name = id.0.string.to_string();
            let k = match cx.g.names.iter().position(|n| *n == name) {
                Some(k) => k,
                None => {
                    cx.g.names.push(name);
                    cx.g.names.len() - 1
                }
            };
            Ok(format!("(call $h_sym (i32.const {}))", k))
        }
        Exp::Assign(lhs, rhs) => Ok(format!("(call $h_put {} {})", exp(cx, lhs)?, exp(cx, rhs)?)),
        Exp::GetAdaptonPointer(p) => Ok(format!("(call $h_get {})", exp(cx, p)?)),
        Exp::Force(p) => Ok(format!("(call $h_force {})", exp(cx, p)?)),
        Exp::Thunk(body) => thunk(cx, body),
        Exp::Call(f, _, arg) if matches!(strip(f), Exp::QuotedAst(_) | Exp::Call(..)) && !matches!(strip(f), Exp::Call(g, ..) if matches!(strip(g), Exp::Var(_) | Exp::Prim(_) | Exp::Dot(..))) => {
            // a symbol applied: `s(1)`, `s(1)(2)`
            Ok(format!("(call $h_symcall {} {})", exp(cx, f)?, exp(cx, arg)?))
        }
        Exp::Call(f, _, arg) => match strip(f) {
            Exp::Dot(obj, field) if field.0.id.0.string.as_str() == "size" => Ok(format!("(call $h_size {})", exp(cx, obj)?)),
            Exp::Prim(Ok(p)) => {
                let id = cx.prim(&format!("{:?}", p));
                // two or three arguments go to the runtime as they are, not packed into a tuple first
                let xs = args(arg);
                match xs.len() {
                    1 => Ok(format!("(call $h_prim (i32.const {}) {})", id, exp(cx, &xs[0])?)),
                    2 => Ok(format!("(call $h_prim2 (i32.const {}) {} {})", id, exp(cx, &xs[0])?, exp(cx, &xs[1])?)),
                    3 => Ok(format!(
                        "(call $h_prim3 (i32.const {}) {} {} {})",
                        id,
                        exp(cx, &xs[0])?,
                        exp(cx, &xs[1])?,
                        exp(cx, &xs[2])?
                    )),
                    _ => Ok(format!("(call $h_prim (i32.const {}) {})", id, exp(cx, arg)?)),
                }
            }
            Exp::Var(id) => {
                let name = id.0.id.0.string.to_string();
                let arity = match cx.funcs.get(&name) {
                    Some(f) => f.params.len(),
                    None => return unsupported(&format!("a call of `{}`, not a compiled function", name)),
                };
                // one parameter takes the argument whole (a tuple, if that is what is passed)
                let xs = if arity == 1 { vec![arg.clone()] } else { args(arg) };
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
            _ => unsupported("a call of something but a named function, a primitive or .size()"),
        },
        _ => unsupported(&format!("{:?}", std::mem::discriminant(&e.0))),
    }
}

/// The variables an expression mentions (an over-approximation of its free ones: the caller keeps those in scope).
fn mentions(e: &Exp_, out: &mut Vec<String>) {
    let mut go = |x: &Exp_| mentions(x, out);
    match &e.0 {
        Exp::Var(id) => {
            let x = id.0.id.0.string.to_string();
            if !out.contains(&x) {
                out.push(x)
            }
        }
        Exp::Paren(a) | Exp::Annot(_, a, _) | Exp::Not(a) | Exp::Un(_, a) | Exp::Do(a) | Exp::Force(a) | Exp::Thunk(a)
        | Exp::GetAdaptonPointer(a) | Exp::Proj(a, _) | Exp::Opt(a) | Exp::Dot(a, _) => go(a),
        Exp::Bin(a, _, b) | Exp::Rel(a, _, b) | Exp::And(a, b) | Exp::Or(a, b) | Exp::Index(a, b) | Exp::Assign(a, b)
        | Exp::Call(a, _, b) => {
            go(a);
            go(b)
        }
        Exp::If(c, t, f) => {
            go(c);
            go(t);
            if let Some(f) = f {
                go(f)
            }
        }
        Exp::Tuple(Delim { vec, .. }) | Exp::Array(_, Delim { vec, .. }) => vec.iter().for_each(|x| go(x)),
        Exp::Block(decs) => decs.vec.iter().for_each(|d| match &d.0 {
            Dec::Exp(x) | Dec::Let(_, x) => go(x),
            _ => {}
        }),
        _ => {}
    }
}

/// `thunk { e }`: e compiled as the function `thunk_k` of the variables it closes over; here, the runtime makes the
/// thunk value (the closure the interpreter would make, so the graph names, compares and reuses it as before).
fn thunk(cx: &mut Cx, body: &Exp_) -> Result<String, String> {
    let mut m = vec![];
    mentions(body, &mut m);
    let free: Vec<String> = m.into_iter().filter(|x| cx.lookup(x).is_some()).collect();
    let k = cx.g.thunks.len();
    cx.g.thunks.push((body.clone(), free.clone()));
    // the body, as its own function
    let mut inner = Cx { funcs: cx.funcs, prims: &mut *cx.prims, g: &mut *cx.g, locals: free.len(), scope: vec![] };
    for (i, x) in free.iter().enumerate() {
        inner.scope.push((x.clone(), i));
    }
    let code = exp(&mut inner, body)?;
    let mut f = format!("  (func $thunk_{k} (export \"thunk_{k}\") ", k = k);
    for _ in free.iter() {
        f.push_str("(param i64) ");
    }
    f.push_str("(result i64)");
    for _ in free.len()..inner.locals {
        f.push_str(" (local i64)");
    }
    f.push_str(" (local $la i64) (local $ra i64)");
    let _ = writeln!(f, "\n    {})", code);
    cx.g.funcs.push_str(&f);
    // here: the closure's values, in order
    let env: Vec<String> = free.iter().map(|x| format!("(local.get {})", cx.lookup(x).unwrap())).collect();
    let mut s = "(call $h_tuple)".to_string();
    for v in env {
        s = format!("(call $h_push {} {})", s, v);
    }
    Ok(format!("(call $h_thunk (i32.const {}) {})", k, s))
}

pub mod mixed;
/// the runtime's side of the compiled code's operations, free of wasmtime (^ticket(1005)): rt (arithmetic, primitives) and
/// mixed_core (the state and operations), used natively by mixed_run and inside the monolithic Wasm by fumola_mono
pub mod rt;
pub mod mixed_core;
/// the linking probe's runtime operations (^ticket(1005)), shared with crates/fumola_rt_probe
pub mod probe_core;
/// the direct-read probe's fixed layout (^ticket(1005)), shared with crates/fumola_rt_probe
pub mod probe_flat;

#[cfg(feature = "run")]
pub mod run;
#[cfg(feature = "run")]
pub mod mixed_run;
