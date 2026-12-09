//! M4, mixed mode at run time: a compiler installed in the interpreter (`fumola_semantics::vm_jit`). A body is
//! compiled the second time the machine is about to interpret it, then runs as Wasm every time after, inside the
//! machine's own run: its graph, its environment, its stack.
//!
//! **One store, re-entered.** Compiled code calls the machine (a hand-over, a call), and the machine may meet
//! another compiled body while it runs: that body runs in the same wasmtime store, through the `Caller` of the import
//! that called the machine, which each such import pushes on a thread-local stack for the duration.

use crate::mixed::{compile_body, Meta};
use crate::run::{arr, array, bin, err, prim_parts, rel, SMALL};
use fumola_semantics::value::{Closed, ClosedFunction, Value, Value_};
use fumola_semantics::vm_jit::{Compiled, Machine};
use fumola_semantics::vm_types::{def::CtxId, Env, Interruption};
use fumola_syntax::ast::{Exp, Exp_, Function};
use fumola_syntax::shared::{FastClone, Share, Shared};
use im_rc::Vector;
use num_bigint::BigUint;
use num_traits::ToPrimitive;
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;
use wasmtime::{AsContextMut, Caller, Engine, Linker, Module as WModule, Store, TypedFunc};

struct Frame {
    env: Env,
    ctx: CtxId,
    meta: Rc<Meta>,
    /// a closure called by its `entry`: its own name and value, which its environment does not bind
    me: Option<(fumola_syntax::ast::Id, Value_)>,
}

/// A compiled body's exports: `run` reads its parameters from the environment; `entry` takes a call's argument
#[derive(Clone)]
pub struct Funcs {
    run: TypedFunc<(), i64>,
    entry: Option<TypedFunc<i64, i64>>,
}

pub struct MHost {
    vals: Vec<Value_>,
    frames: Vec<Frame>,
    mach: Vec<*mut (dyn Machine + 'static)>,
    scratch: Vec<(usize, i64)>,
    pending: Option<Interruption>,
    /// the compiler that owns this store (set once it is made)
    jit: *const Jit,
    /// definitions resolved by the machine, by context and name
    defs: HashMap<(CtxId, fumola_syntax::ast::Id), Value_>,
    /// a module's members, by the module value's address (kept alive here) and the member's name
    members: HashMap<(usize, fumola_syntax::ast::Id), (Value_, Value_)>,
    pub stats: Stats,
}

#[derive(Debug, Default, Clone)]
pub struct Stats {
    /// bodies compiled, and refused (a non-local exit, or wasm rejecting the module)
    pub compiled: usize,
    pub refused: usize,
    /// compiled bodies run, hand-overs to the machine, and calls made through it
    pub runs: usize,
    pub delegations: usize,
    pub calls: usize,
    /// hand-overs by the form handed back, and module names resolved through the machine
    pub by_kind: HashMap<String, usize>,
    pub defs_resolved: usize,
    /// fields read through the machine (a module's member the first time), and primitives called through it
    pub dots: usize,
    pub primcalls: usize,
    /// calls of compiled closures made Wasm to Wasm, not through the machine
    pub direct: usize,
    /// pushes onto an owned array, and how many of them were in place
    pub apush: usize,
    pub apush_in_place: usize,
    /// compiled closures called by `entry`, the argument as is
    pub entries: usize,
}

thread_local! {
    /// microseconds spent compiling: translating to Wasm and wasmtime's own compile (Cranelift), and instantiating
    pub static COMPILE_US: std::cell::Cell<u64> = std::cell::Cell::new(0);
}

impl MHost {
    fn enc(&mut self, v: Value_) -> i64 {
        if let Value::Nat(n) = &*v {
            if let Some(k) = n.to_u64() {
                if k < SMALL {
                    return ((k << 1) | 1) as i64;
                }
            }
        }
        match &*v {
            Value::Unit => return 0,
            Value::Bool(true) => return 2,
            Value::Bool(false) => return 4,
            _ => {}
        }
        self.vals.push(v);
        ((self.vals.len() - 1) << 1) as i64
    }
    fn dec(&self, w: i64) -> Value_ {
        if w & 1 == 1 {
            Value::Nat(BigUint::from((w >> 1) as u64)).share()
        } else if w == 0 {
            Value::Unit.share()
        } else {
            self.vals[(w >> 1) as usize].clone()
        }
    }
    fn frame(&self) -> &Frame {
        self.frames.last().expect("a compiled body's frame")
    }
    /// the environment for a hand-over or a closure: the body's, with the compiled scope's variables set
    fn scoped_env(&mut self) -> Env {
        let mut env = self.frame().env.fast_clone();
        if let Some((n, f)) = &self.frame().me {
            env.insert(n.clone(), f.fast_clone());
        }
        let sets: Vec<(usize, i64)> = self.scratch.drain(..).collect();
        for (k, w) in sets {
            let id = self.frame().meta.ids[k].clone();
            env.insert(id, self.dec(w));
        }
        env
    }
}

thread_local! {
    /// the import calls now inside the machine, innermost last: where a nested compiled body runs
    static CALLERS: RefCell<Vec<*mut ()>> = RefCell::new(vec![]);
}

/// Call the machine from an import, with this import's `Caller` where a nested compiled body can find it.
fn with_machine<R>(c: &mut Caller<'_, MHost>, cat: usize, f: impl FnOnce(&mut dyn Machine) -> Result<R, Interruption>) -> wasmtime::Result<R> {
    let m = *c.data().mach.last().expect("a machine");
    CALLERS.with(|s| s.borrow_mut().push(c as *mut Caller<'_, MHost> as *mut ()));
    // safety: the machine outlives the compiled body's run, which pushed it, and is used by one caller at a time
    prof::enter(cat);
    let r = f(unsafe { &mut *m });
    prof::leave();
    CALLERS.with(|s| s.borrow_mut().pop());
    match r {
        Ok(v) => Ok(v),
        Err(i) => {
            c.data_mut().pending = Some(i);
            err("interrupted in the machine")
        }
    }
}


/// Where the time goes (FUMOLA_JIT_PROF=1): self time by what is running, switched at each boundary between Wasm,
/// the host imports and the machine. Off, it costs one thread-local read per boundary.
pub mod prof {
    use std::cell::RefCell;
    use std::time::Instant;
    pub const NAMES: [&str; 37] = ["interp", "wasm", "import", "deleg", "mcall", "dot", "var", "primcall", "compile", "i:bin", "i:rel", "i:tuple", "i:array", "i:push", "i:finish", "i:proj", "i:index", "i:size", "i:prim", "i:prim2", "i:prim3", "i:env", "i:dset", "i:deleg", "i:closure", "i:match", "i:call", "i:bang", "i:isobj", "i:field", "i:dotm", "i:apush", "i:primcall", "i:opt", "i:isnull", "i:isopt", "i:unopt"];
    /// each host import's own category, in the linker's order (the "import" category itself is then unused)
    pub const IMPORT_BASE: usize = 9;
    pub const INTERP: usize = 0;
    pub const WASM: usize = 1;
    pub const IMPORT: usize = 2;
    pub const DELEG: usize = 3;
    pub const MCALL: usize = 4;
    pub const DOT: usize = 5;
    pub const VAR: usize = 6;
    pub const PRIMCALL: usize = 7;
    pub const COMPILE: usize = 8;
    pub struct P {
        stack: Vec<usize>,
        last: Instant,
        pub ns: [u128; 37],
        pub switches: u64,
        /// the counts each time the program read the clock
        pub snaps: Vec<[u128; 37]>,
    }
    thread_local! {
        pub static PROF: RefCell<Option<P>> = RefCell::new(None);
    }
    /// whether `start` ran: every import's guard reads only this when profiling is off (not the thread-local)
    static ON: std::sync::atomic::AtomicBool = std::sync::atomic::AtomicBool::new(false);
    pub fn start() {
        ON.store(true, std::sync::atomic::Ordering::Relaxed);
        PROF.with(|p| *p.borrow_mut() = Some(P { stack: vec![INTERP], last: Instant::now(), ns: [0; 37], switches: 0, snaps: vec![] }));
        fumola_semantics::vm_jit::set_clock_hook(Some(tick));
    }
    #[inline]
    pub fn enter(cat: usize) {
        if !ON.load(std::sync::atomic::Ordering::Relaxed) {
            return;
        }
        PROF.with(|p| {
            if let Some(p) = p.borrow_mut().as_mut() {
                let now = Instant::now();
                let top = *p.stack.last().unwrap();
                p.ns[top] += (now - p.last).as_nanos();
                p.last = now;
                p.stack.push(cat);
                p.switches += 1;
            }
        })
    }
    #[inline]
    pub fn leave() {
        if !ON.load(std::sync::atomic::Ordering::Relaxed) {
            return;
        }
        PROF.with(|p| {
            if let Some(p) = p.borrow_mut().as_mut() {
                let now = Instant::now();
                let top = p.stack.pop().unwrap();
                p.ns[top] += (now - p.last).as_nanos();
                p.last = now;
            }
        })
    }
    /// counts as `cat` until dropped
    pub struct Guard;
    impl Guard {
        #[inline]
        pub fn new(cat: usize) -> Guard {
            enter(cat);
            Guard
        }
    }
    impl Drop for Guard {
        #[inline]
        fn drop(&mut self) {
            leave()
        }
    }
    /// run `f` counted as `cat`
    #[inline]
    pub fn within<R>(cat: usize, f: impl FnOnce() -> R) -> R {
        enter(cat);
        let r = f();
        leave();
        r
    }
    /// a cut, where the program reads the clock
    pub fn tick() {
        PROF.with(|p| {
            if let Some(p) = p.borrow_mut().as_mut() {
                let now = Instant::now();
                let top = *p.stack.last().unwrap();
                p.ns[top] += (now - p.last).as_nanos();
                p.last = now;
                let ns = p.ns;
                p.snaps.push(ns);
            }
        })
    }
    /// each cut's counts in microseconds, one line: "PROF_SNAPS a,b,...;a,b,...;..." (categories in NAMES order)
    pub fn snaps() -> Option<String> {
        PROF.with(|p| {
            let b = p.borrow();
            let p = b.as_ref()?;
            let rows: Vec<String> = p.snaps.iter().map(|r| r.iter().map(|t| (t / 1000).to_string()).collect::<Vec<_>>().join(",")).collect();
            Some(format!("PROF_NAMES {}\nPROF_SNAPS {}", NAMES.join(","), rows.join(";")))
        })
    }
    /// "name ms ..." for each category, and the number of switches
    pub fn report() -> Option<String> {
        PROF.with(|p| {
            let mut b = p.borrow_mut();
            let p = b.as_mut()?;
            let now = Instant::now();
            let top = *p.stack.last().unwrap();
            p.ns[top] += (now - p.last).as_nanos();
            p.last = now;
            let parts: Vec<String> = NAMES.iter().zip(p.ns.iter()).map(|(n, t)| format!("{} {:.1}", n, *t as f64 / 1e6)).collect();
            Some(format!("PROF_MS {} switches {}", parts.join(" "), p.switches))
        })
    }
}

const THRESHOLD: u32 = 2;

enum Entry {
    Seen(u32, Exp_),
    Refused(Exp_),
    Ready(Exp_, Rc<Meta>, Rc<WModule>, Option<Funcs>),
}

pub struct Jit {
    linker: Linker<MHost>,
    engine: Engine,
    store: RefCell<Option<Store<MHost>>>,
    cache: RefCell<HashMap<usize, Entry>>,
    /// (for tests) every compile's failure reason, and how many
    pub refusals: RefCell<HashMap<String, usize>>,
}

fn key(e: &Exp_) -> usize {
    let x: &Exp = &e.0;
    x as *const Exp as usize
}

impl Jit {
    pub fn new() -> Result<Rc<Jit>, String> {
        let mut config = wasmtime::Config::new();
        config.max_wasm_stack(512 << 20);
        config.wasm_tail_call(true);
        // FUMOLA_JIT_PERFMAP=1: name each compiled function for `perf` (/tmp/perf-<pid>.map)
        if std::env::var("FUMOLA_JIT_PERFMAP").map(|v| v == "1").unwrap_or(false) {
            config.profiler(wasmtime::ProfilingStrategy::PerfMap);
        }
        let engine = Engine::new(&config).map_err(|e| e.to_string())?;
        let linker = linker(&engine).map_err(|e| format!("link: {:#}", e))?;
        let store = Store::new(
            &engine,
            MHost { vals: vec![Value::Unit.share(), Value::Bool(true).share(), Value::Bool(false).share()], frames: vec![], mach: vec![], scratch: vec![], pending: None, jit: std::ptr::null(), defs: HashMap::new(), members: HashMap::new(), stats: Stats::default() },
        );
        let j = Rc::new(Jit { linker, engine, store: RefCell::new(Some(store)), cache: RefCell::new(HashMap::new()), refusals: RefCell::new(HashMap::new()) });
        let p: *const Jit = Rc::as_ptr(&j);
        j.store.borrow_mut().as_mut().unwrap().data_mut().jit = p;
        Ok(j)
    }

    pub fn stats(&self) -> Stats {
        self.store.borrow().as_ref().map(|s| s.data().stats.clone()).unwrap_or_default()
    }

    fn refuse(&self, k: usize, body: &Exp_, why: String) {
        *self.refusals.borrow_mut().entry(why).or_insert(0) += 1;
        self.cache.borrow_mut().insert(k, Entry::Refused(body.clone()));
    }

    /// The body's compiled code, compiling it now if this is its second run; None to interpret it.
    fn prepare(&self, body: &Exp_, func: Option<&Function>) -> Option<(Rc<Meta>, Rc<WModule>, Option<Funcs>)> {
        let k = key(body);
        {
            let mut cache = self.cache.borrow_mut();
            match cache.get_mut(&k) {
                Some(Entry::Refused(_)) => return None,
                Some(Entry::Ready(_, m, w, f)) => return Some((m.clone(), w.clone(), f.clone())),
                Some(Entry::Seen(n, _)) if *n + 1 < THRESHOLD => {
                    *n += 1;
                    return None;
                }
                Some(Entry::Seen(..)) => {}
                None => {
                    if THRESHOLD > 1 {
                        cache.insert(k, Entry::Seen(1, body.clone()));
                        return None;
                    }
                }
            }
        }
        let t0 = std::time::Instant::now();
        prof::enter(prof::COMPILE);
        let r = self.compile(k, body, func);
        prof::leave();
        COMPILE_US.with(|c| c.set(c.get() + t0.elapsed().as_micros() as u64));
        r
    }

    fn compile(&self, k: usize, body: &Exp_, func: Option<&Function>) -> Option<(Rc<Meta>, Rc<WModule>, Option<Funcs>)> {
        match compile_body(body, func) {
            Err(why) => {
                self.refuse(k, body, why);
                None
            }
            Ok(b) => match WModule::new(&self.engine, &b.wat) {
                Err(e) => {
                    self.refuse(k, body, format!("wasm: {:#}", e).lines().next().unwrap_or("").to_string());
                    None
                }
                Ok(w) => {
                    let (m, w) = (Rc::new(b.meta), Rc::new(w));
                    self.cache.borrow_mut().insert(k, Entry::Ready(body.clone(), m.clone(), w.clone(), None));
                    Some((m, w, None))
                }
            },
        }
    }

    fn run_in(
        &self,
        mut c: impl AsContextMut<Data = MHost>,
        body: &Exp_,
        meta: Rc<Meta>,
        module: &WModule,
        func: Option<Funcs>,
        m: &mut dyn Machine,
        ctx: &CtxId,
        env: &Env,
        arg: Option<i64>,
        me: Option<(fumola_syntax::ast::Id, Value_)>,
    ) -> Result<Value_, Interruption> {
        let other = |e: wasmtime::Error| Interruption::Other(format!("compiled code: {:#}", e));
        let func = match func {
            Some(f) => f,
            None => {
                let t0 = std::time::Instant::now();
                let inst = prof::within(prof::COMPILE, || self.linker.instantiate(&mut c, module)).map_err(other)?;
                COMPILE_US.with(|c| c.set(c.get() + t0.elapsed().as_micros() as u64));
                let run = inst.get_typed_func::<(), i64>(&mut c, "run").map_err(other)?;
                let entry = if meta.entry { Some(inst.get_typed_func::<i64, i64>(&mut c, "entry").map_err(other)?) } else { None };
                let f = Funcs { run, entry };
                if let Some(Entry::Ready(_, _, _, slot)) = self.cache.borrow_mut().get_mut(&key(body)) {
                    *slot = Some(f.clone());
                }
                self.cache.borrow_mut().get(&key(body)).map(|_| ());
                c.as_context_mut().data_mut().stats.compiled += 1;
                f
            }
        };
        let base = {
            let mut cx = c.as_context_mut();
            let h = cx.data_mut();
            h.stats.runs += 1;
            h.frames.push(Frame { env: env.fast_clone(), ctx: ctx.clone(), meta, me });
            // safety: popped below, before `m` goes out of scope
            let mp: *mut (dyn Machine + '_) = m;
            h.mach.push(unsafe { std::mem::transmute::<*mut (dyn Machine + '_), *mut (dyn Machine + 'static)>(mp) });
            h.vals.len()
        };
        prof::enter(prof::WASM);
        let r = match (arg, &func.entry) {
            (Some(a), Some(e)) => e.call(&mut c, a),
            _ => func.run.call(&mut c, ()),
        };
        prof::leave();
        let mut cx = c.as_context_mut();
        let h = cx.data_mut();
        h.frames.pop();
        h.mach.pop();
        let out = match r {
            Ok(w) => Ok(h.dec(w)),
            Err(e) => Err(h.pending.take().unwrap_or_else(|| other(e))),
        };
        h.vals.truncate(base);
        out
    }
}

impl Compiled for Jit {
    fn try_run(&self, m: &mut dyn Machine, ctx: &CtxId, env: &Env, body: &Exp_, func: Option<&Function>) -> Option<Result<Value_, Interruption>> {
        let (meta, module, f) = self.prepare(body, func)?;
        let outer = self.store.borrow_mut().take();
        Some(match outer {
            Some(mut store) => {
                let r = self.run_in(&mut store, body, meta, &module, f, m, ctx, env, None, None);
                *self.store.borrow_mut() = Some(store);
                r
            }
            None => {
                let top = CALLERS.with(|s| s.borrow().last().copied());
                match top {
                    // safety: the import that pushed it is still running, below us on the stack
                    Some(p) => {
                        let caller = unsafe { &mut *(p as *mut Caller<'static, MHost>) };
                        self.run_in(caller, body, meta, &module, f, m, ctx, env, None, None)
                    }
                    None => return None,
                }
            }
        })
    }
}

/// Run a program interpreted, with this compiler installed: its value, and what the compiler did.
pub fn eval_mixed(src: &str) -> Result<(Value_, Stats, HashMap<String, usize>), String> {
    let jit = Jit::new()?;
    fumola_semantics::vm_jit::install(Some(jit.clone()));
    let r = fumola::eval::eval(src);
    fumola_semantics::vm_jit::install(None);
    let v = r.map_err(|e| format!("{:?}", e))?;
    let stats = jit.stats();
    let refusals = jit.refusals.borrow().clone();
    Ok((v, stats, refusals))
}

fn linker(engine: &Engine) -> wasmtime::Result<Linker<MHost>> {
    let mut l: Linker<MHost> = Linker::new(engine);
    l.func_wrap("fumola", "bin", |mut c: Caller<'_, MHost>, op: i32, a: i64, b: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 0); // bin
        let h = c.data_mut();
        let r = bin(op, &h.dec(a), &h.dec(b))?;
        Ok(h.enc(r))
    })?;
    l.func_wrap("fumola", "rel", |c: Caller<'_, MHost>, op: i32, a: i64, b: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 1); // rel
        let h = c.data();
        Ok(if rel(op, &h.dec(a), &h.dec(b))? { 2 } else { 4 })
    })?;
    l.func_wrap("fumola", "tuple", |mut c: Caller<'_, MHost>| -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 2); // tuple
        let h = c.data_mut();
        h.vals.push(Value::Tuple(Vector::new()).share());
        ((h.vals.len() - 1) << 1) as i64
    })?;
    l.func_wrap("fumola", "array", |mut c: Caller<'_, MHost>| -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 3); // array
        let h = c.data_mut();
        h.vals.push(arr(Vector::new()));
        ((h.vals.len() - 1) << 1) as i64
    })?;
    l.func_wrap("fumola", "push", |mut c: Caller<'_, MHost>, b: i64, v: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 4); // push
        let h = c.data_mut();
        let x = h.dec(v);
        let i = (b >> 1) as usize;
        // the builder's own slot: in place when no one else holds the value
        let unit = h.vals[0].clone();
        let mut cur = std::mem::replace(&mut h.vals[i], unit);
        let done = match Shared::get_mut(&mut cur) {
            Some(Value::Tuple(vs)) | Some(Value::Array(_, vs)) => {
                vs.push_back(x.clone());
                true
            }
            _ => false,
        };
        h.vals[i] = cur;
        if done {
            return Ok(b);
        }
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
            _ => return err("a push onto something that is not a tuple or an array"),
        };
        h.vals[i] = next;
        Ok(b)
    })?;
    l.func_wrap("fumola", "finish", |_c: Caller<'_, MHost>, b: i64| -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 5); /* finish */ b })?;
    l.func_wrap("fumola", "proj", |mut c: Caller<'_, MHost>, t: i64, k: i32| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 6); // proj
        let h = c.data_mut();
        let x = match &*h.dec(t) {
            Value::Tuple(vs) => vs.get(k as usize).cloned().ok_or_else(|| wasmtime::Error::msg("a projection past the tuple"))?,
            _ => return err("a projection of something but a tuple"),
        };
        Ok(h.enc(x))
    })?;
    l.func_wrap("fumola", "index", |mut c: Caller<'_, MHost>, a: i64, i: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 7); // index
        let h = c.data_mut();
        let v = h.dec(a);
        let k = if i & 1 == 1 {
            (i >> 1) as usize
        } else {
            match &*h.dec(i) {
                Value::Nat(n) => n.to_usize().unwrap_or(usize::MAX),
                _ => return err("an index that is not a Nat"),
            }
        };
        let x = match &*v {
            Value::Array(_, vs) => vs.get(k).cloned().ok_or_else(|| wasmtime::Error::msg("IndexOutOfBounds"))?,
            _ => return err("an index into something but an array"),
        };
        Ok(h.enc(x))
    })?;
    l.func_wrap("fumola", "size", |mut c: Caller<'_, MHost>, a: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 8); // size
        let h = c.data_mut();
        let n = match &*h.dec(a) {
            Value::Array(_, vs) => vs.len(),
            _ => array(&h.dec(a))?.len(),
        };
        if (n as u64) < SMALL {
            return Ok((((n as u64) << 1) | 1) as i64);
        }
        Ok(h.enc(Value::Nat(BigUint::from(n)).share()))
    })?;
    l.func_wrap("fumola", "prim", |mut c: Caller<'_, MHost>, id: i32, a: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 9); // prim
        let h = c.data_mut();
        let meta = h.frame().meta.clone();
        let name = &meta.prims[id as usize];
        let parts: Vec<Value_> = match &*h.dec(a) {
            Value::Tuple(vs) => vs.iter().cloned().collect(),
            _ => vec![h.dec(a)],
        };
        let r = prim_parts(name, &parts)?;
        Ok(h.enc(r))
    })?;
    l.func_wrap("fumola", "prim2", |mut c: Caller<'_, MHost>, id: i32, a: i64, b: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 10); // prim2
        let h = c.data_mut();
        let meta = h.frame().meta.clone();
        let name = &meta.prims[id as usize];
        let r = prim_parts(name, &[h.dec(a), h.dec(b)])?;
        Ok(h.enc(r))
    })?;
    l.func_wrap("fumola", "prim3", |mut c: Caller<'_, MHost>, id: i32, a: i64, b: i64, x: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 11); // prim3
        let h = c.data_mut();
        let meta = h.frame().meta.clone();
        let name = &meta.prims[id as usize];
        let r = prim_parts(name, &[h.dec(a), h.dec(b), h.dec(x)])?;
        Ok(h.enc(r))
    })?;
    l.func_wrap("fumola", "env", |mut c: Caller<'_, MHost>, k: i32| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 12); // env
        let (id, ctx, found) = {
            let h = c.data_mut();
            let id = h.frame().meta.ids[k as usize].clone();
            let found = h.frame().env.get(&id).map(|v| v.fast_clone()).or_else(|| match &h.frame().me {
                Some((n, f)) if *n == id => Some(f.fast_clone()),
                _ => None,
            });
            (id, h.frame().ctx.clone(), found)
        };
        let v = match found {
            Some(v) => v,
            None => {
                // a definition of the context (a module's top-level name), resolved by the machine once per context
                let cached = c.data().defs.get(&(ctx.clone(), id.clone())).cloned();
                match cached {
                    Some(v) => v,
                    None => {
                        c.data_mut().stats.defs_resolved += 1;
                        let v = with_machine(&mut c, prof::VAR, |m| m.var(&ctx, &id))?;
                        c.data_mut().defs.insert((ctx, id), v.fast_clone());
                        v
                    }
                }
            }
        };
        Ok(c.data_mut().enc(v))
    })?;
    l.func_wrap("fumola", "dset", |mut c: Caller<'_, MHost>, k: i32, v: i64| {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 13); // dset
        c.data_mut().scratch.push((k as usize, v));
    })?;
    l.func_wrap("fumola", "deleg", |mut c: Caller<'_, MHost>, k: i32| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 14); // deleg
        let (env, ctx, node) = {
            let h = c.data_mut();
            h.stats.delegations += 1;
            let kind = h.frame().meta.kinds[k as usize].clone();
            *h.stats.by_kind.entry(kind).or_insert(0) += 1;
            let env = h.scoped_env();
            (env, h.frame().ctx.clone(), h.frame().meta.nodes[k as usize].clone())
        };
        let v = with_machine(&mut c, prof::DELEG, |m| m.eval(&ctx, env, &node))?;
        Ok(c.data_mut().enc(v))
    })?;
    l.func_wrap("fumola", "closure", |mut c: Caller<'_, MHost>, k: i32| -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 15); // closure
        let h = c.data_mut();
        let env = h.scoped_env();
        let f = h.frame().meta.funcs[k as usize].clone();
        let v = Value::Function(ClosedFunction(Closed { ctx: h.frame().ctx.clone(), env, content: f })).share();
        h.enc(v)
    })?;
    l.func_wrap("fumola", "match", |mut c: Caller<'_, MHost>, k: i32, v: i64| -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 16); // match
        let h = c.data_mut();
        let (pat, names) = h.frame().meta.pats[k as usize].clone();
        match fumola_semantics::vm_match::pattern_matches(Env::new(), &pat.0, h.dec(v)) {
            None => -2,
            Some(env) => {
                let vs: Vector<Value_> = names.iter().map(|n| env.get(n).cloned().unwrap_or_else(|| Value::Unit.share())).collect();
                h.enc(Value::Tuple(vs).share())
            }
        }
    })?;
    l.func_wrap("fumola", "call", |mut c: Caller<'_, MHost>, f: i64, a: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 17); // call
        let (fv, av) = {
            let h = c.data_mut();
            h.stats.calls += 1;
            (h.dec(f), h.dec(a))
        };
        // a compiled closure: bound as the machine binds it, and run here, Wasm to Wasm, with no machine steps
        if let Some(cf) = fumola_semantics::vm_jit::closure_parts(&fv) {
            let jit = c.data().jit;
            // safety: the Jit owns the store this call runs in, so it outlives the call
            let jit: &Jit = unsafe { &*jit };
            if let Some((meta, module, func)) = jit.prepare(&cf.0.content.exp, Some(&cf.0.content)) {
                // plain-variable parameters: the argument goes to `entry` as is, in the closure's own environment
                if meta.entry {
                    c.data_mut().stats.direct += 1;
                    c.data_mut().stats.entries += 1;
                    let m = *c.data().mach.last().expect("a machine");
                    let ctx = cf.0.ctx.clone();
                    let body = cf.0.content.exp.fast_clone();
                    let env = cf.0.env.fast_clone();
                    let me = cf.0.content.name.as_ref().map(|n| (n.0.id(), fv.fast_clone()));
                    // a slot of its own (one more reference), so the callee never pushes in place onto the caller's
                    let a2 = { let h = c.data_mut(); let v = h.dec(a); h.enc(v) };
                    // safety: as with_machine's
                    let r = jit.run_in(&mut c, &body, meta, &module, func, unsafe { &mut *m }, &ctx, &env, Some(a2), me);
                    return match r {
                        Ok(v) => Ok(c.data_mut().enc(v)),
                        Err(i) => {
                            c.data_mut().pending = Some(i);
                            err("interrupted in a compiled callee")
                        }
                    };
                }
                if let Some(env) = fumola_semantics::vm_jit::bind_call(&fv, av.fast_clone()) {
                    c.data_mut().stats.direct += 1;
                    let m = *c.data().mach.last().expect("a machine");
                    let ctx = cf.0.ctx.clone();
                    let body = cf.0.content.exp.fast_clone();
                    // safety: as with_machine's
                    let r = jit.run_in(&mut c, &body, meta, &module, func, unsafe { &mut *m }, &ctx, &env, None, None);
                    return match r {
                        Ok(v) => Ok(c.data_mut().enc(v)),
                        Err(i) => {
                            c.data_mut().pending = Some(i);
                            err("interrupted in a compiled callee")
                        }
                    };
                }
            }
        }
        let v = with_machine(&mut c, prof::MCALL, |m| m.call(fv, av))?;
        Ok(c.data_mut().enc(v))
    })?;
    l.func_wrap("fumola", "bang", |mut c: Caller<'_, MHost>, a: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 18); // bang
        let h = c.data_mut();
        let v = match &*h.dec(a) {
            Value::Option(v) => v.fast_clone(),
            Value::Null => return err("`!` of null in compiled code (the machine would leave for the enclosing `do ?`)"),
            _ => return err("`!` of something but an option"),
        };
        Ok(h.enc(v))
    })?;
    l.func_wrap("fumola", "isobj", |c: Caller<'_, MHost>, a: i64| -> i32 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 19); // isobj
        (a & 1 == 0 && a > 4 && matches!(&*c.data().dec(a), Value::Object(_))) as i32
    })?;
    l.func_wrap("fumola", "field", |mut c: Caller<'_, MHost>, a: i64, k: i32| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 20); // field
        let h = c.data_mut();
        let id = h.frame().meta.ids[k as usize].clone();
        let v = match &*h.dec(a) {
            Value::Object(fs) => match fs.get(&id) {
                Some(f) => f.val.fast_clone(),
                None => return err("a record without that field"),
            },
            _ => return err("a field of something but a record"),
        };
        Ok(h.enc(v))
    })?;
    l.func_wrap("fumola", "dotm", |mut c: Caller<'_, MHost>, a: i64, k: i32| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 21); // dotm
        let (obj, field) = {
            let h = c.data_mut();
            (h.dec(a), h.frame().meta.fields[k as usize].clone())
        };
        let is_module = matches!(&*obj, Value::Module(_));
        let key = (&*obj as *const Value as usize, field.0.clone());
        if is_module {
            if let Some((_, v)) = c.data().members.get(&key) {
                let v = v.fast_clone();
                return Ok(c.data_mut().enc(v));
            }
        }
        c.data_mut().stats.dots += 1;
        let v = with_machine(&mut c, prof::DOT, |m| m.dot(obj.fast_clone(), &field))?;
        if is_module {
            c.data_mut().members.insert(key, (obj, v.fast_clone()));
        }
        Ok(c.data_mut().enc(v))
    })?;
    // `prim "arrayPushBack" (a, v)` where the compiler found `a` owned (mixed.rs `reads`): no Wasm local but this
    // one holds its handle, so when the runtime holds no other reference either, push in place, in the same slot
    l.func_wrap("fumola", "apush", |mut c: Caller<'_, MHost>, a: i64, v: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 22); // apush
        let h = c.data_mut();
        let x = h.dec(v);
        h.stats.apush += 1;
        if a & 1 == 0 && a > 4 {
            let i = (a >> 1) as usize;
            let unit = h.vals[0].clone();
            let mut cur = std::mem::replace(&mut h.vals[i], unit);
            let done = match Shared::get_mut(&mut cur) {
                Some(Value::Array(_, vs)) => {
                    vs.push_back(x.clone());
                    true
                }
                _ => false,
            };
            h.vals[i] = cur;
            if done {
                h.stats.apush_in_place += 1;
                return Ok(a);
            }
        }
        let r = prim_parts("ArrayPushBack", &[h.dec(a), x])?;
        Ok(h.enc(r))
    })?;
    l.func_wrap("fumola", "isnull", |c: Caller<'_, MHost>, a: i64| -> i32 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 25); // isnull
        let h = c.data();
        (a & 1 == 0 && a > 4 && matches!(&*h.vals[(a >> 1) as usize], Value::Null)) as i32
    })?;
    l.func_wrap("fumola", "isopt", |c: Caller<'_, MHost>, a: i64| -> i32 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 26); // isopt
        let h = c.data();
        (a & 1 == 0 && a > 4 && matches!(&*h.vals[(a >> 1) as usize], Value::Option(_))) as i32
    })?;
    l.func_wrap("fumola", "unopt", |mut c: Caller<'_, MHost>, a: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 27); // unopt
        let h = c.data_mut();
        let v = match &*h.dec(a) {
            Value::Option(v) => v.fast_clone(),
            _ => return err("`?p` against something but an option"),
        };
        Ok(h.enc(v))
    })?;
    l.func_wrap("fumola", "primcall", |mut c: Caller<'_, MHost>, k: i32, a: i64| -> wasmtime::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 23); // primcall
        let (f, arg) = {
            let h = c.data_mut();
            h.stats.primcalls += 1;
            (Value::PrimFunction(h.frame().meta.primfs[k as usize].clone()).share(), h.dec(a))
        };
        let v = with_machine(&mut c, prof::PRIMCALL, |m| m.call(f, arg))?;
        Ok(c.data_mut().enc(v))
    })?;
    l.func_wrap("fumola", "opt", |mut c: Caller<'_, MHost>, a: i64| -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 24); // opt
        let h = c.data_mut();
        let v = Value::Option(h.dec(a)).share();
        h.enc(v)
    })?;
    Ok(l)
}
