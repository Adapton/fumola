//! M4, mixed mode (docs/wasm-compiler.md): one body at a time (a thunk's, or a closure's), compiled to run inside
//! the interpreter, which stays in charge (`fumola_semantics::vm_jit`).
//!
//! **Every expression compiles.** A form the compiler covers runs as Wasm; any other is handed back to the machine
//! whole (`$h_deleg`), with the compiled code's variables in scope put in its environment first (`$h_dset`), so
//! graph operations, modules, objects, text, and everything else keep their one implementation. A body is refused
//! only if it can leave by a non-local exit (`return`, `break`, `throw`), which would cross the watermark. `e!` is
//! compiled, its null case an error here where the machine would leave for the enclosing `do ? {}` (none of the
//! bench's code reaches it).
//!
//! **Variables.** Bound in the body: Wasm locals. Free: read from the body's environment where used (`$h_env`).
//! **Calls** go through the machine (`$h_call`), so a compiled callee runs compiled; a named closure's call of
//! itself, when its parameters are plain variables, is a direct Wasm call, a tail call in tail position.

use super::{rel_fn, strip, strip_pat, tag, ARITH};

/// Bools cross into the interpreter as Bools, so here they are the handles of the runtime's two Bool values (slots
/// 1 and 2), not the small Nats 1 and 0 of the standalone compiler.
const TRUE: &str = "(i64.const 2)";
const FALSE: &str = "(i64.const 4)";

fn arith() -> String {
    ARITH
        .replace("(func $bool (param $c i32) (result i64) (i64.or (i64.shl (i64.extend_i32_u (local.get $c)) (i64.const 1)) (i64.const 1)))",
                 "(func $bool (param $c i32) (result i64) (select (i64.const 2) (i64.const 4) (local.get $c)))")
        .replace("(func $truthy (param $v i64) (result i32) (i64.eq (local.get $v) (i64.const 3)))",
                 "(func $truthy (param $v i64) (result i32) (i64.eq (local.get $v) (i64.const 2)))")
}
use fumola_syntax::ast::{BinOp, CasesPos, Dec, Delim, Exp, Exp_, Function, Id, Literal, Pat, Pat_, ProjIndex, UnOp};
use std::fmt::Write;

/// What the compiled code's indices name, for the runtime's side of the imports.
#[derive(Debug, Clone, Default)]
pub struct Meta {
    /// variable names (`$h_env`, `$h_dset`)
    pub ids: Vec<Id>,
    /// expressions handed to the machine, and each one's form (for counting what is handed back)
    pub nodes: Vec<Exp_>,
    pub kinds: Vec<String>,
    /// closures made here (`func` declarations and function expressions)
    pub funcs: Vec<Function>,
    /// patterns matched by the runtime, and the names each binds, in the order of the tuple it answers
    pub pats: Vec<(Pat_, Vec<Id>)>,
    /// primitives called directly
    pub prims: Vec<String>,
    /// primitives called through the machine's own (`$h_primcall`), and fields read through its `Dot` (`$h_dotm`)
    pub primfs: Vec<fumola_syntax::ast::PrimFunction>,
    pub fields: Vec<fumola_syntax::ast::Id_>,
    /// whether the module exports `entry`, taking a call's argument as is (a closure with plain-variable parameters)
    pub entry: bool,
}

#[derive(Debug, Clone)]
pub struct Body {
    pub wat: String,
    pub meta: Meta,
    /// the parameters `run` reads from the environment and passes to `$body`, when the body is a closure's with
    /// plain-variable parameters
    pub params: Vec<Id>,
}

/// A form not covered: the caller hands the expression to the machine instead.
struct Unsupported;

struct Cx {
    meta: Meta,
    locals: usize,
    scope: Vec<(Id, usize)>,
    /// the closure's own name, and its parameter count, for direct self-calls
    me: Option<(Id, usize)>,
    /// whether the expression being compiled is in tail position (a switch's cases and a block's last are then too)
    tail: bool,
    /// set by `exp_tail` just before it compiles a self-call in tail position, taken by that call
    self_tail: bool,
    /// parameters whose array no one else can see while this body runs (`owned`), pushed onto in place
    owned: Vec<String>,
}

const PRIMS: &[&str] = &["ArrayPushBack", "ArraySplitAt", "ArraySlice", "ArrayConcat"];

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
  (import "fumola" "env" (func $h_env (param i32) (result i64)))
  (import "fumola" "dset" (func $h_dset (param i32 i64)))
  (import "fumola" "deleg" (func $h_deleg (param i32) (result i64)))
  (import "fumola" "closure" (func $h_closure (param i32) (result i64)))
  (import "fumola" "match" (func $h_match (param i32 i64) (result i64)))
  (import "fumola" "call" (func $h_call (param i64 i64) (result i64)))
  (import "fumola" "opt" (func $h_opt (param i64) (result i64)))
  (import "fumola" "bang" (func $h_bang (param i64) (result i64)))
  (import "fumola" "isobj" (func $h_isobj (param i64) (result i32)))
  (import "fumola" "field" (func $h_field (param i64 i32) (result i64)))
  (import "fumola" "dotm" (func $h_dotm (param i64 i32) (result i64)))
  (import "fumola" "primcall" (func $h_primcall (param i32 i64) (result i64)))
  (import "fumola" "apush" (func $h_apush (param i64 i64) (result i64)))
  (import "fumola" "isnull" (func $h_isnull (param i64) (result i32)))
  (import "fumola" "isopt" (func $h_isopt (param i64) (result i32)))
  (import "fumola" "unopt" (func $h_unopt (param i64) (result i64)))
"#;

/// Which of the boundary changes are on (FUMOLA_JIT_STEPS, default all): 0 none, 1 in-place pushes, 2 also calls
/// by `entry` and inline patterns, 3 also switches on a tuple without building it, 4 also direct handles (an element, a
/// field or an option's content crosses as a borrowed address, not a new slot; mixed_core `borrow`), 5 also an array's
/// element and size read on a fast path small enough to inline (mixed_core `index_fast`; arrays in a fixed layout), 6 also a tuple's field and an option's content read so
/// (`proj_fast`, `unopt_fast`; tuples inline). For timing the
/// steps against each other in one job, on one runner.
pub fn steps() -> u32 {
    static S: std::sync::OnceLock<u32> = std::sync::OnceLock::new();
    *S.get_or_init(|| std::env::var("FUMOLA_JIT_STEPS").ok().and_then(|v| v.parse().ok()).unwrap_or(6))
}

/// A body's identity across runs and builds (^ticket(1005), the monolithic Wasm): FNV-1a over its generated text, which
/// the compiler makes deterministically (it keeps vectors, never hash maps), so the runtime compiled to Wasm finds a
/// body's precompiled function by compiling it again and hashing the text.
pub fn wat_hash(wat: &str) -> u64 {
    let mut h: u64 = 0xcbf29ce484222325;
    for b in wat.bytes() {
        h ^= b as u64;
        h = h.wrapping_mul(0x100000001b3);
    }
    h
}

/// How often a name appears in an expression's printed form (as a quoted string: every Id prints its name so).
fn occ<T: std::fmt::Debug>(e: &T, p: &str) -> usize {
    format!("{:?}", e).matches(&format!("{:?}", p)).count()
}

fn is_var(e: &Exp_, p: &str) -> bool {
    matches!(strip(e), Exp::Var(id) if id.0.id().string.as_str() == p)
}

/// `prim "arrayPushBack" (p, e)`: its element expression, when its array is the variable `p`.
fn push_onto(x: &Exp_, p: &str) -> Option<Exp_> {
    if let Exp::Call(f, _, arg) = strip(x) {
        if let Exp::Prim(Ok(prim)) = strip(f) {
            if format!("{:?}", prim) == "ArrayPushBack" {
                let xs = args(arg);
                if xs.len() == 2 && is_var(&xs[0], p) {
                    return Some(xs[1].clone());
                }
            }
        }
    }
    None
}

/// Ownership (^ticket(1004), unboxing): the occurrences of variable `p` in `e` that only read it through an import,
/// which takes the value (a reference count) and copies no raw handle into another Wasm local: `p.size()`, `p[i]`,
/// `p.f`, an argument to a call that is not a self-call, a tuple's element, an operand; anything handed to the machine
/// or captured by a closure; and `prim "arrayPushBack" (p, e)` as a self-call's argument. If every occurrence of `p` is
/// one of these (`owned`), its handle has no alias in Wasm, and a push in a tail self-call can update the array in
/// place whenever the runtime holds no other reference to it.
fn reads(e: &Exp_, p: &str, me: &str) -> usize {
    reads_at(e, p, me, false)
}

/// `reads`, where `tail` says the expression is the body's result: `p` itself there leaves for the runtime, which
/// takes the value (a tail self-call's frame is gone by then, and a non-tail self-call turns ownership off)
fn reads_at(e: &Exp_, p: &str, me: &str, tail: bool) -> usize {
    let used = |x: &Exp_| if is_var(x, p) { 1 } else { reads(x, p, me) };
    let rt = |x: &Exp_| reads_at(x, p, me, tail);
    match &e.0 {
        Exp::Paren(x) | Exp::Annot(_, x, _) => rt(x),
        Exp::Var(_) => (tail && is_var(e, p)) as usize,
        Exp::Object(_) | Exp::ObjectBlock(..) | Exp::Function(_) | Exp::Thunk(_) | Exp::Variant(..) => occ(&e.0, p),
        Exp::Call(f, _, arg) => {
            if is_var(f, me) {
                args(arg).iter().map(|a| match push_onto(a, p) {
                    Some(x) => 1 + reads(&x, p, me),
                    None => reads(a, p, me),
                }).sum()
            } else {
                let nf = match strip(f) {
                    Exp::Dot(o, _) if is_var(o, p) => 1,
                    _ => reads(f, p, me),
                };
                let na = match strip(arg) {
                    Exp::Tuple(Delim { vec, .. }) => vec.iter().map(|x| used(x)).sum(),
                    _ => used(arg),
                };
                nf + na
            }
        }
        Exp::Tuple(Delim { vec, .. }) => vec.iter().map(|x| used(x)).sum(),
        Exp::Index(a, i) => used(a) + used(i),
        Exp::Dot(o, _) | Exp::Proj(o, _) | Exp::Opt(o) | Exp::Bang(o) | Exp::Not(o) | Exp::Un(_, o) => used(o),
        Exp::Bin(a, _, b) | Exp::Rel(a, _, b) => used(a) + used(b),
        Exp::And(a, b) | Exp::Or(a, b) => reads(a, p, me) + reads(b, p, me),
        Exp::If(c, t, f) => used(c) + rt(t) + f.as_ref().map(|f| rt(f)).unwrap_or(0),
        Exp::Block(decs) => {
            let n = decs.vec.len();
            decs.vec
                .iter()
                .enumerate()
                .map(|(i, d)| match &d.0 {
                    Dec::Exp(x) => reads_at(x, p, me, tail && i + 1 == n),
                    Dec::Let(_, x) => reads(x, p, me),
                    Dec::Func(_) => occ(&d.0, p),
                    _ => 0,
                })
                .sum()
        }
        Exp::Switch(s, cases) => {
            reads(s, p, me) + cases.cases().map(|cs| cs.vec.iter().map(|c| rt(&c.0.exp)).sum::<usize>()).unwrap_or(0)
        }
        Exp::Do(x) | Exp::DoOpt(x) | Exp::Ignore(x) => reads(x, p, me),
        _ => 0,
    }
}

/// The parameters of a closure's body that are owned (see `reads`), and pushed onto somewhere.
fn owned_params(body: &Exp_, params: &[Id], me: &Id) -> Vec<String> {
    let me = me.string.as_str();
    let text = format!("{:?}", body.0);
    params
        .iter()
        .map(|p| p.string.as_str().to_string())
        .filter(|p| {
            let all = text.matches(&format!("{:?}", p)).count();
            all > 0 && text.contains("ArrayPushBack") && reads_at(body, p, me, true) == all
        })
        .collect()
}

/// Whether a body can leave by a non-local exit. (Conservative, by its printed form: a `return` inside a nested
/// function refuses the outer body too, which then runs interpreted, as before.)
fn escapes(e: &Exp_) -> bool {
    let s = format!("{:?}", e.0);
    ["Return(", "Break(", "Throw(", "Label("].iter().any(|k| s.contains(k))
}

fn plain_params(p: &Pat_) -> Option<Vec<Id>> {
    match strip_pat(p) {
        Pat::Var(id) => Some(vec![id.0.clone()]),
        Pat::Tuple(Delim { vec, .. }) => {
            let mut out = vec![];
            for q in vec.iter() {
                match strip_pat(q) {
                    Pat::Var(id) => out.push(id.0.clone()),
                    _ => return None,
                }
            }
            Some(out)
        }
        _ => None,
    }
}

/// The names a pattern binds, in order; `None` for forms the runtime's matcher answers but this does not list.
fn binds(p: &Pat_, out: &mut Vec<Id>) -> Option<()> {
    match &p.0 {
        Pat::Wild | Pat::Literal(_) | Pat::UnOpLiteral(..) | Pat::Annot(_) => Some(()),
        Pat::Var(id) => {
            out.push(id.0.clone());
            Some(())
        }
        Pat::Tuple(Delim { vec, .. }) => {
            for q in vec.iter() {
                binds(q, out)?;
            }
            Some(())
        }
        Pat::Optional(q) | Pat::Paren(q) | Pat::AnnotPat(q, _) => binds(q, out),
        Pat::Variant(_, Some(q)) => binds(q, out),
        Pat::Variant(_, None) => Some(()),
        _ => None,
    }
}

/// Compile a body: a thunk's (`func` None) or a closure's.
pub fn compile_body(body: &Exp_, func: Option<&Function>) -> Result<Body, String> {
    if escapes(body) {
        return Err("a non-local exit".into());
    }
    let plain = func.and_then(|f| plain_params(&f.input));
    let params = plain.clone().unwrap_or_default();
    let me = match (func, &plain) {
        (Some(f), Some(ps)) => f.name.as_ref().map(|n| (n.0.id(), ps.len())),
        _ => None,
    };
    let owned = match &me {
        Some((m, _)) if steps() >= 1 => owned_params(body, &params, m),
        _ => vec![],
    };
    let fresh = |owned: Vec<String>| {
        let mut cx = Cx { meta: Meta::default(), locals: params.len(), scope: vec![], me: me.clone(), tail: false, self_tail: false, owned };
        for (i, p) in params.iter().enumerate() {
            cx.scope.push((p.clone(), i));
        }
        let code = exp_tail(&mut cx, body);
        (cx, code)
    };
    let (mut cx, mut code) = fresh(owned.clone());
    // a self-call not in tail position keeps its caller's frame, and with it a raw handle the callee might update:
    // then no in-place pushes
    if !owned.is_empty() && code.contains("(call $body ") {
        let again = fresh(vec![]);
        cx = again.0;
        code = again.1;
    }
    let a = arith();
    assert!(a.contains("(i64.const 2) (i64.const 4)") && a.contains("(i64.const 2)))"), "the Bool encoding");
    let mut wat = format!("(module\n{}{}", IMPORTS, a);
    wat.push_str("  (func $body ");
    for _ in params.iter() {
        wat.push_str("(param i64) ");
    }
    wat.push_str("(result i64)");
    for _ in params.len()..cx.locals {
        wat.push_str(" (local i64)");
    }
    let _ = writeln!(wat, " (local $la i64) (local $ra i64)\n    {})", code);
    wat.push_str("  (func (export \"run\") (result i64)\n    (return_call $body");
    for p in params.iter() {
        let k = id_index(&mut cx, p);
        let _ = write!(wat, " (call $h_env (i32.const {}))", k);
    }
    wat.push_str("))\n");
    // a closure's call from compiled code: the argument as is, no environment built for the parameters
    if plain.is_some() && func.is_some() && steps() >= 2 {
        cx.meta.entry = true;
        wat.push_str("  (func (export \"entry\") (param $a i64) (result i64)\n    (return_call $body");
        match params.len() {
            1 => wat.push_str(" (local.get $a)"),
            n => {
                for k in 0..n {
                    let _ = write!(wat, " (call $h_proj (local.get $a) (i32.const {}))", k);
                }
            }
        }
        wat.push_str("))\n");
    }
    wat.push_str(")\n");
    Ok(Body { wat, meta: cx.meta, params })
}

fn id_index(cx: &mut Cx, x: &Id) -> usize {
    match cx.meta.ids.iter().position(|y| y == x) {
        Some(k) => k,
        None => {
            cx.meta.ids.push(x.clone());
            cx.meta.ids.len() - 1
        }
    }
}

impl Cx {
    fn lookup(&self, x: &Id) -> Option<usize> {
        self.scope.iter().rev().find(|(n, _)| n == x).map(|(_, i)| *i)
    }
    fn fresh(&mut self) -> usize {
        self.locals += 1;
        self.locals - 1
    }
    /// the scope's variables put in the next hand-over's environment, outermost first so inner ones win
    fn dsets(&mut self) -> String {
        let mut s = String::new();
        let scope = self.scope.clone();
        for (x, slot) in scope.iter() {
            let k = id_index(self, x);
            let _ = write!(s, "(call $h_dset (i32.const {}) (local.get {})) ", k, slot);
        }
        s
    }
}

/// Hand an expression to the machine, with the compiled scope's variables in its environment.
fn deleg(cx: &mut Cx, e: &Exp_) -> String {
    let k = cx.meta.nodes.len();
    cx.meta.nodes.push(e.clone());
    let d = format!("{:?}", e.0);
    let form: String = d.chars().take_while(|c| c.is_alphanumeric()).collect();
    // a call's form names what is called, which is what decides the hand-over
    let kind = match strip(e) {
        Exp::Call(f, _, _) => format!("Call of {}", format!("{:?}", strip(f)).chars().take_while(|c| c.is_alphanumeric()).collect::<String>()),
        Exp::Literal(l) => format!("Literal {}", format!("{:?}", l).chars().take_while(|c| c.is_alphanumeric()).collect::<String>()),
        Exp::Bin(_, op, _) => format!("Bin {:?}", op),
        _ => form,
    };
    cx.meta.kinds.push(kind);
    format!("(block (result i64) {}(call $h_deleg (i32.const {})))", cx.dsets(), k)
}

/// Compile, or hand to the machine if a form inside is not covered.
fn exp(cx: &mut Cx, e: &Exp_) -> String {
    exp_at(cx, e, false)
}

fn exp_at(cx: &mut Cx, e: &Exp_, tail: bool) -> String {
    let depth = cx.scope.len();
    let saved = std::mem::replace(&mut cx.tail, tail);
    let r = match exp_(cx, e) {
        Ok(s) => s,
        Err(Unsupported) => {
            cx.scope.truncate(depth);
            deleg(cx, e)
        }
    };
    cx.tail = saved;
    r
}

fn exp_tail(cx: &mut Cx, e: &Exp_) -> String {
    match &e.0 {
        Exp::Paren(f) | Exp::Annot(_, f, _) => exp_tail(cx, f),
        Exp::If(c, t, Some(f)) => {
            let c = exp(cx, c);
            let (t, f) = (exp_tail(cx, t), exp_tail(cx, f));
            format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", c, t, f)
        }
        Exp::Switch(..) | Exp::Block(..) => exp_at(cx, e, true),
        Exp::Call(f, _, _) if self_call(cx, f) => {
            cx.self_tail = true;
            let s = exp(cx, e);
            cx.self_tail = false;
            if s.starts_with("(call $body") {
                s.replacen("(call $body", "(return_call $body", 1)
            } else {
                s
            }
        }
        _ => exp(cx, e),
    }
}

fn self_call(cx: &Cx, f: &Exp_) -> bool {
    match (strip(f), &cx.me) {
        (Exp::Var(id), Some((me, _))) => id.0.id() == *me && cx.lookup(me).is_none(),
        _ => false,
    }
}

fn args(e: &Exp_) -> Vec<Exp_> {
    match strip(e) {
        Exp::Tuple(Delim { vec, .. }) => vec.iter().cloned().collect(),
        _ => vec![e.clone()],
    }
}

fn build(cx: &mut Cx, start: &str, xs: &[Exp_]) -> String {
    let mut s = format!("(call {})", start);
    for x in xs.iter() {
        let v = exp(cx, x);
        s = format!("(call $h_push {} {})", s, v);
    }
    format!("(call $h_finish {})", s)
}

/// Bind a pattern to the value in local `v`: plain variables and tuples of them inline; any other pattern by the
/// runtime's matcher, which answers a tuple of the bound values or -2 for no match. Returns the code that binds,
/// and the code (an i32) that tests for a match, if the pattern can fail.
fn bind(cx: &mut Cx, p: &Pat_, v: usize) -> Result<(String, Option<String>), Unsupported> {
    match strip_pat(p) {
        Pat::Wild => return Ok((String::new(), None)),
        Pat::Var(id) => {
            cx.scope.push((id.0.clone(), v));
            return Ok((String::new(), None));
        }
        _ => {}
    }
    if let Some(xs) = plain_params(p) {
        if matches!(strip_pat(p), Pat::Tuple(_)) {
            let mut out = String::new();
            for (k, x) in xs.iter().enumerate() {
                let slot = cx.fresh();
                let _ = write!(out, "(local.set {} (call $h_proj (local.get {}) (i32.const {}))) ", slot, v, k);
                cx.scope.push((x.clone(), slot));
            }
            return Ok((out, None));
        }
    }
    // patterns of null, options, tuples, literals and variables: tested inline (an i32, binding as it goes)
    let depth = cx.scope.len();
    match if steps() >= 2 { inline_pat(cx, p, v) } else { None } {
        Some((test, true)) => return Ok((String::new(), Some(test))),
        Some((test, false)) => return Ok((format!("(drop {}) ", test), None)),
        None => cx.scope.truncate(depth),
    }
    let mut names = vec![];
    binds(p, &mut names).ok_or(Unsupported)?;
    let k = cx.meta.pats.len();
    cx.meta.pats.push((p.clone(), names.clone()));
    let m = cx.fresh();
    let mut out = format!("(local.set {} (call $h_match (i32.const {}) (local.get {}))) ", m, k, v);
    let test = format!("(i64.ne (local.get {}) (i64.const -2))", m);
    let mut binds_code = String::new();
    for (i, x) in names.iter().enumerate() {
        let slot = cx.fresh();
        let _ = write!(binds_code, "(local.set {} (call $h_proj (local.get {}) (i32.const {}))) ", slot, m, i);
        cx.scope.push((x.clone(), slot));
    }
    out.push_str(&format!("(if {} (then {})) ", test, binds_code));
    Ok((out, Some(test)))
}

/// A pattern tested inline against local `v`: an i32 expression that binds the pattern's variables as it tests, and
/// whether it can fail; `None` for a form left to the runtime's matcher.
fn inline_pat(cx: &mut Cx, p: &Pat_, v: usize) -> Option<(String, bool)> {
    let and = |a: String, b: String| format!("(if (result i32) {} (then {}) (else (i32.const 0)))", a, b);
    match strip_pat(p) {
        Pat::Wild => Some(("(i32.const 1)".into(), false)),
        Pat::Var(id) => {
            cx.scope.push((id.0.clone(), v));
            Some(("(i32.const 1)".into(), false))
        }
        Pat::Literal(Literal::Null) => Some((format!("(call $h_isnull (local.get {}))", v), true)),
        Pat::Literal(Literal::Bool(b)) => Some((format!("(i64.eq (local.get {}) {})", v, if *b { TRUE } else { FALSE }), true)),
        Pat::Literal(Literal::Unit) => Some(("(i32.const 1)".into(), false)),
        Pat::Literal(Literal::Nat(n)) => {
            let n: i64 = n.replace('_', "").parse().ok()?;
            if n >= (1i64 << 40) {
                return None;
            }
            Some((format!("(i64.eq (local.get {}) {})", v, tag(n)), true))
        }
        Pat::Optional(q) => {
            let slot = cx.fresh();
            let (t, _) = inline_pat(cx, q, slot)?;
            let inner = format!("(block (result i32) (local.set {} (call $h_unopt (local.get {}))) {})", slot, v, t);
            Some((and(format!("(call $h_isopt (local.get {}))", v), inner), true))
        }
        Pat::Tuple(Delim { vec, .. }) => {
            let mut test = String::from("(i32.const 1)");
            let mut can_fail = false;
            let mut sets = String::new();
            let qs: Vec<Pat_> = vec.iter().cloned().collect();
            let mut parts = vec![];
            for (k, q) in qs.iter().enumerate() {
                let slot = cx.fresh();
                let _ = write!(sets, "(local.set {} (call $h_proj (local.get {}) (i32.const {}))) ", slot, v, k);
                let (t, f) = inline_pat(cx, q, slot)?;
                can_fail |= f;
                parts.push(t);
            }
            for t in parts.into_iter().rev() {
                test = if test == "(i32.const 1)" { t } else { and(t, test) };
            }
            Some((format!("(block (result i32) {}{})", sets, test), can_fail))
        }
        _ => None,
    }
}

/// Whether `inline_pat` takes a pattern (the same cases, without compiling it).
fn inlineable(p: &Pat_) -> bool {
    match strip_pat(p) {
        Pat::Wild | Pat::Var(_) => true,
        Pat::Literal(Literal::Null) | Pat::Literal(Literal::Bool(_)) | Pat::Literal(Literal::Unit) => true,
        Pat::Literal(Literal::Nat(n)) => n.replace('_', "").parse::<i64>().map(|n| n < (1i64 << 40)).unwrap_or(false),
        Pat::Optional(q) => inlineable(q),
        Pat::Tuple(Delim { vec, .. }) => vec.iter().all(inlineable),
        _ => false,
    }
}

/// Step 3: `switch (a, b, ...)` where every case is `_` or a tuple of inline patterns. The components go to locals
/// and each case tests them one by one, so the tuple is never built (a `tuple`, a `push` each and a `finish`), nor
/// taken apart again (a `proj` each, per case). `None` for any other switch.
fn tuple_switch(cx: &mut Cx, scrut: &Exp_, cases: &CasesPos, tail: bool) -> Option<String> {
    if steps() < 3 {
        return None;
    }
    let comps = match strip(scrut) {
        Exp::Tuple(Delim { vec, .. }) if vec.len() >= 2 => vec.iter().cloned().collect::<Vec<Exp_>>(),
        _ => return None,
    };
    let cs = cases.cases()?;
    let fits = cs.vec.iter().all(|c| match strip_pat(&c.0.pat) {
        Pat::Wild => true,
        Pat::Tuple(Delim { vec, .. }) => vec.len() == comps.len() && vec.iter().all(inlineable),
        _ => false,
    });
    if !fits {
        return None;
    }
    let mut out = String::new();
    let mut slots = vec![];
    for e in comps.iter() {
        let v = exp(cx, e);
        let slot = cx.fresh();
        let _ = write!(out, "(local.set {} {}) ", slot, v);
        slots.push(slot);
    }
    let and = |a: String, b: String| format!("(if (result i32) {} (then {}) (else (i32.const 0)))", a, b);
    let mut body = String::new();
    for c in cs.vec.iter() {
        let depth = cx.scope.len();
        let (test, can_fail) = match strip_pat(&c.0.pat) {
            Pat::Tuple(Delim { vec, .. }) => {
                let qs: Vec<Pat_> = vec.iter().cloned().collect();
                let mut parts = vec![];
                let mut can_fail = false;
                for (q, slot) in qs.iter().zip(slots.iter()) {
                    let (t, f) = inline_pat(cx, q, *slot)?;
                    can_fail |= f;
                    parts.push(t);
                }
                let mut test = String::from("(i32.const 1)");
                for t in parts.into_iter().rev() {
                    test = if test == "(i32.const 1)" { t } else { and(t, test) };
                }
                (test, can_fail)
            }
            _ => ("(i32.const 1)".to_string(), false),
        };
        let b = if tail { exp_tail(cx, &c.0.exp) } else { exp(cx, &c.0.exp) };
        cx.scope.truncate(depth);
        if can_fail {
            let _ = write!(body, "(if {} (then (br $sw {}))) ", test, b);
        } else {
            // a test that cannot fail may still bind as it goes: run it, then the body
            let _ = write!(body, "(drop {}) (br $sw {}) ", test, b);
            break;
        }
    }
    let _ = write!(out, "(block $sw (result i64) {} unreachable)", body);
    Some(format!("(block (result i64) {})", out))
}

fn block(cx: &mut Cx, decs: &[fumola_syntax::ast::Dec_], tail: bool) -> Result<String, Unsupported> {
    if decs.is_empty() {
        return Ok("(i64.const 0)".into());
    }
    let depth = cx.scope.len();
    let mut out = String::new();
    for (i, d) in decs.iter().enumerate() {
        let last = i + 1 == decs.len();
        match &d.0 {
            Dec::Exp(e) => {
                let v = if last && tail { exp_tail(cx, e) } else { exp(cx, e) };
                if last {
                    out.push_str(&v);
                } else {
                    let _ = write!(out, "(drop {}) ", v);
                }
            }
            Dec::Let(p, e) => {
                let v = exp(cx, e);
                let slot = cx.fresh();
                let _ = write!(out, "(local.set {} {}) ", slot, v);
                let (code, test) = bind(cx, p, slot)?;
                out.push_str(&code);
                if let Some(t) = test {
                    // a refutable let that fails: the machine's error, by handing it the same declaration's value
                    let _ = write!(out, "(if (i32.eqz {}) (then unreachable)) ", t);
                }
                if last {
                    out.push_str("(i64.const 0)");
                }
            }
            Dec::Func(f) => {
                let name = f.name.as_ref().map(|n| n.0.id()).ok_or(Unsupported)?;
                let k = cx.meta.funcs.len();
                cx.meta.funcs.push(f.clone());
                let slot = cx.fresh();
                let _ = write!(out, "(local.set {} (block (result i64) {}(call $h_closure (i32.const {})))) ", slot, cx.dsets(), k);
                cx.scope.push((name, slot));
                if last {
                    let _ = write!(out, "(local.get {})", slot);
                }
            }
            _ => return Err(Unsupported),
        }
    }
    cx.scope.truncate(depth);
    Ok(format!("(block (result i64) {})", out))
}

fn exp_(cx: &mut Cx, e: &Exp_) -> Result<String, Unsupported> {
    Ok(match &e.0 {
        Exp::Literal(Literal::Nat(s)) => {
            let n: i64 = s.replace('_', "").parse().map_err(|_| Unsupported)?;
            if n >= (1i64 << 62) {
                return Err(Unsupported);
            }
            tag(n)
        }
        Exp::Literal(Literal::Bool(b)) => (if *b { TRUE } else { FALSE }).to_string(),
        Exp::Literal(Literal::Unit) => "(i64.const 0)".into(),
        Exp::Paren(e) | Exp::Annot(_, e, _) => exp(cx, e),
        Exp::Var(id) => {
            let x = id.0.id();
            match cx.lookup(&x) {
                Some(i) => format!("(local.get {})", i),
                None if x.string.starts_with('@') => return Err(Unsupported),
                None => format!("(call $h_env (i32.const {}))", id_index(cx, &x)),
            }
        }
        Exp::Bin(a, op, b) => {
            let f = match op {
                BinOp::Add => "$add",
                BinOp::Sub => "$sub",
                BinOp::Mul => "$mul",
                BinOp::Div => "$div",
                BinOp::Mod => "$mod",
                _ => return Err(Unsupported),
            };
            let (a, b) = (exp(cx, a), exp(cx, b));
            format!("(call {} {} {})", f, a, b)
        }
        Exp::Rel(a, op, b) => {
            let (a, b) = (exp(cx, a), exp(cx, b));
            let (o, k) = rel_fn(op);
            format!(
                "(block (result i64) {a} {b} (local.set $ra) (local.set $la) \
                 (if (result i64) (call $small2 (local.get $la) (local.get $ra)) \
                   (then (call $bool ({o} (local.get $la) (local.get $ra)))) \
                   (else (call $h_rel (i32.const {k}) (local.get $la) (local.get $ra)))))",
                a = a,
                b = b,
                o = o,
                k = k
            )
        }
        Exp::Not(a) | Exp::Un(UnOp::Not, a) => format!("(i64.xor {} (i64.const 6))", exp(cx, a)),
        Exp::And(a, b) => {
            let (a, b) = (exp(cx, a), exp(cx, b));
            format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", a, b, FALSE)
        }
        Exp::Or(a, b) => {
            let (a, b) = (exp(cx, a), exp(cx, b));
            format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", a, TRUE, b)
        }
        Exp::If(c, t, f) => {
            let c = exp(cx, c);
            let t = exp(cx, t);
            let f = match f {
                Some(f) => exp(cx, f),
                None => "(i64.const 0)".into(),
            };
            format!("(if (result i64) (call $truthy {}) (then {}) (else {}))", c, t, f)
        }
        Exp::Block(decs) => {
            let tail = cx.tail;
            block(cx, &decs.vec.iter().cloned().collect::<Vec<_>>(), tail)?
        }
        Exp::Tuple(Delim { vec, .. }) => {
            let xs: Vec<Exp_> = vec.iter().cloned().collect();
            if xs.is_empty() {
                "(i64.const 0)".into()
            } else {
                build(cx, "$h_tuple", &xs)
            }
        }
        Exp::Array(fumola_syntax::ast::Mut::Const, Delim { vec, .. }) => {
            let xs: Vec<Exp_> = vec.iter().cloned().collect();
            build(cx, "$h_array", &xs)
        }
        Exp::Index(a, i) => {
            let (a, i) = (exp(cx, a), exp(cx, i));
            format!("(call $h_index {} {})", a, i)
        }
        Exp::Proj(t, ProjIndex::Usize(k)) => format!("(call $h_proj {} (i32.const {}))", exp(cx, t), k),
        Exp::Opt(a) => format!("(call $h_opt {})", exp(cx, a)),
        Exp::Bang(a) => format!("(call $h_bang {})", exp(cx, a)),
        // a record's field read here; anything else with fields (a module, an actor) handed to the machine whole
        // a record's field read here; anything else with fields (a module's member, above all) through the machine's
        // `Dot`, a module's members cached by the runtime
        Exp::Dot(obj, field) => {
            let o = exp(cx, obj);
            let t = cx.fresh();
            let k = id_index(cx, &field.0.id());
            let fk = cx.meta.fields.len();
            cx.meta.fields.push(field.0.id_());
            format!(
                "(block (result i64) (local.set {t} {o}) (if (result i64) (call $h_isobj (local.get {t})) (then (call $h_field (local.get {t}) (i32.const {k}))) (else (call $h_dotm (local.get {t}) (i32.const {fk})))))",
                t = t,
                o = o,
                k = k,
                fk = fk
            )
        }
        Exp::Switch(scrut, cases) => {
            let tail = cx.tail;
            if let Some(s) = tuple_switch(cx, scrut, cases, tail) {
                return Ok(s);
            }
            let v = exp(cx, scrut);
            let slot = cx.fresh();
            let mut out = format!("(local.set {} {}) ", slot, v);
            // each case: bind; if it matched, its body is the switch's value (br out); else the next case
            let mut body = String::new();
            for c in cases.cases().ok_or(Unsupported)?.vec.iter() {
                let depth = cx.scope.len();
                let (code, test) = bind(cx, &c.0.pat, slot)?;
                let b = if tail { exp_tail(cx, &c.0.exp) } else { exp(cx, &c.0.exp) };
                match test {
                    None => {
                        let _ = write!(body, "{} (br $sw {}) ", code, b);
                        cx.scope.truncate(depth);
                        break;
                    }
                    Some(t) => {
                        let _ = write!(body, "{} (if {} (then (br $sw {}))) ", code, t, b);
                    }
                }
                cx.scope.truncate(depth);
            }
            let _ = write!(out, "(block $sw (result i64) {} unreachable)", body);
            format!("(block (result i64) {})", out)
        }
        Exp::Call(f, _, arg) => match strip(f) {
            Exp::Dot(obj, field) if field.0.id.0.string.as_str() == "size" => format!("(call $h_size {})", exp(cx, obj)),
            Exp::Prim(Ok(p)) => {
                let name = format!("{:?}", p);
                if !PRIMS.contains(&name.as_str()) {
                    // any other primitive: the machine's own, called with the argument compiled here
                    let k = cx.meta.primfs.len();
                    cx.meta.primfs.push(p.clone());
                    return Ok(format!("(call $h_primcall (i32.const {}) {})", k, exp(cx, arg)));
                }
                let id = match cx.meta.prims.iter().position(|q| *q == name) {
                    Some(i) => i,
                    None => {
                        cx.meta.prims.push(name);
                        cx.meta.prims.len() - 1
                    }
                };
                let xs = args(arg);
                let vs: Vec<String> = xs.iter().map(|x| exp(cx, x)).collect();
                match vs.len() {
                    2 => format!("(call $h_prim2 (i32.const {}) {} {})", id, vs[0], vs[1]),
                    3 => format!("(call $h_prim3 (i32.const {}) {} {} {})", id, vs[0], vs[1], vs[2]),
                    _ => format!("(call $h_prim (i32.const {}) {})", id, exp(cx, arg)),
                }
            }
            Exp::QuotedAst(_) | Exp::Call(..) => return Err(Unsupported),
            _ if self_call(cx, f) => {
                let tail_call = std::mem::replace(&mut cx.self_tail, false);
                let n = cx.me.as_ref().unwrap().1;
                let xs = if n == 1 { vec![arg.clone()] } else { args(arg) };
                if xs.len() != n {
                    return Err(Unsupported);
                }
                let mut vs: Vec<String> = vec![];
                for x in xs.iter() {
                    // an owned array pushed onto in a tail self-call, and named nowhere else in the call: in place
                    let own = if !tail_call {
                        None
                    } else {
                        cx.owned.clone().into_iter().find_map(|p| {
                            let e = push_onto(x, &p)?;
                            if occ(&arg.0, &p) != 1 {
                                return None;
                            }
                            let slot = cx.scope.iter().rev().find(|(y, _)| y.string.as_str() == p).map(|(_, i)| *i)?;
                            Some((slot, e))
                        })
                    };
                    match own {
                        Some((slot, e)) => {
                            let v = exp(cx, &e);
                            vs.push(format!("(call $h_apush (local.get {}) {})", slot, v))
                        }
                        None => vs.push(exp(cx, x)),
                    }
                }
                format!("(call $body {})", vs.join(" "))
            }
            _ => {
                let fv = exp(cx, f);
                let av = exp(cx, arg);
                format!("(call $h_call {} {})", fv, av)
            }
        },
        _ => return Err(Unsupported),
    })
}
