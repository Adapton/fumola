//! M4, mixed mode at run time: a compiler installed in the interpreter (`fumola_semantics::vm_jit`). A body is
//! compiled the second time the machine is about to interpret it, then runs as Wasm every time after, inside the
//! machine's own run: its graph, its environment, its stack.
//!
//! **One store, re-entered.** Compiled code calls the machine (a hand-over, a call), and the machine may meet
//! another compiled body while it runs: that body runs in the same wasmtime store, through the `Caller` of the import
//! that called the machine, which each such import pushes on a thread-local stack for the duration.

use crate::mixed::{compile_body, Meta};
pub use crate::mixed_core::{prof, MHost, Stats, COMPILE_US};
use crate::mixed_core::*;
use crate::rt::err;
use fumola_semantics::value::{Value, Value_};
use fumola_semantics::vm_jit::{Compiled, Machine};
use fumola_semantics::vm_types::{def::CtxId, Env, Interruption};
use fumola_syntax::ast::{Exp, Exp_, Function};
use fumola_syntax::shared::{FastClone, Share};
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;
use wasmtime::{AsContextMut, Caller, Engine, Linker, Module as WModule, Store, TypedFunc};

/// A compiled body's exports: `run` reads its parameters from the environment; `entry` takes a call's argument
#[derive(Clone)]
pub struct Funcs {
    run: TypedFunc<(), i64>,
    entry: Option<TypedFunc<i64, i64>>,
}

thread_local! {
    /// the import calls now inside the machine, innermost last: where a nested compiled body runs
    static CALLERS: RefCell<Vec<*mut ()>> = RefCell::new(vec![]);
}

/// The operations (mixed_core) as host imports: the state is the store's, the machine is reached as `with_machine`
/// does, and a compiled closure is called Wasm to Wasm through the Jit that owns the store.
impl Cx for Caller<'_, MHost> {
    fn h(&mut self) -> &mut MHost {
        self.data_mut()
    }
    fn machine<R>(&mut self, cat: usize, f: impl FnOnce(&mut dyn Machine) -> Result<R, Interruption>) -> anyhow::Result<R> {
        with_machine(self, cat, f)
    }
    fn call_compiled(&mut self, fv: &Value_, a: i64, av: &Value_) -> Option<anyhow::Result<i64>> {
        let c = self;
        // a compiled closure: bound as the machine binds it, and run here, Wasm to Wasm, with no machine steps
        let cf = fumola_semantics::vm_jit::closure_parts(fv)?;
        // safety: the Jit owns the store this call runs in, so it outlives the call
        let jit: &Jit = unsafe { &*(c.data().jit as *const Jit) };
        let (meta, module, func) = jit.prepare(&cf.0.content.exp, Some(&cf.0.content))?;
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
            let a2 = {
                let h = c.data_mut();
                let v = h.dec(a);
                h.enc(v)
            };
            // safety: as with_machine's
            let r = jit.run_in(&mut *c, &body, meta, &module, func, unsafe { &mut *m }, &ctx, &env, Some(a2), me);
            return Some(match r {
                Ok(v) => Ok(c.data_mut().enc(v)),
                Err(i) => {
                    c.data_mut().pending = Some(i);
                    err("interrupted in a compiled callee")
                }
            });
        }
        let env = fumola_semantics::vm_jit::bind_call(fv, av.fast_clone())?;
        c.data_mut().stats.direct += 1;
        let m = *c.data().mach.last().expect("a machine");
        let ctx = cf.0.ctx.clone();
        let body = cf.0.content.exp.fast_clone();
        // safety: as with_machine's
        let r = jit.run_in(&mut *c, &body, meta, &module, func, unsafe { &mut *m }, &ctx, &env, None, None);
        Some(match r {
            Ok(v) => Ok(c.data_mut().enc(v)),
            Err(i) => {
                c.data_mut().pending = Some(i);
                err("interrupted in a compiled callee")
            }
        })
    }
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
            MHost::new(),
        );
        let j = Rc::new(Jit { linker, engine, store: RefCell::new(Some(store)), cache: RefCell::new(HashMap::new()), refusals: RefCell::new(HashMap::new()) });
        let p: *const Jit = Rc::as_ptr(&j);
        j.store.borrow_mut().as_mut().unwrap().data_mut().jit = p as *const ();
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
            Ok(b) => match {
                // FUMOLA_JIT_DUMP=<dir>: keep each body's text, named by its hash, for the monolithic Wasm (^ticket(1005))
                if let Ok(dir) = std::env::var("FUMOLA_JIT_DUMP") {
                    let _ = std::fs::write(format!("{}/{:016x}.wat", dir, crate::mixed::wat_hash(&b.wat)), &b.wat);
                }
                WModule::new(&self.engine, &b.wat)
            } {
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
    l.func_wrap("fumola", "bin", |mut c: Caller<'_, MHost>, op: i32, a: i64, b: i64| -> wasmtime::Result<i64> { op_bin(&mut c, op, a, b) })?;
    l.func_wrap("fumola", "rel", |mut c: Caller<'_, MHost>, op: i32, a: i64, b: i64| -> wasmtime::Result<i64> { op_rel(&mut c, op, a, b) })?;
    l.func_wrap("fumola", "tuple", |mut c: Caller<'_, MHost>| -> i64 { op_tuple(&mut c) })?;
    l.func_wrap("fumola", "array", |mut c: Caller<'_, MHost>| -> i64 { op_array(&mut c) })?;
    l.func_wrap("fumola", "push", |mut c: Caller<'_, MHost>, b: i64, v: i64| -> wasmtime::Result<i64> { op_push(&mut c, b, v) })?;
    l.func_wrap("fumola", "finish", |mut c: Caller<'_, MHost>, b: i64| -> i64 { op_finish(&mut c, b) })?;
    l.func_wrap("fumola", "proj", |mut c: Caller<'_, MHost>, t: i64, k: i32| -> wasmtime::Result<i64> {
        if let Some(w) = c.data().proj_fast(t, k) {
            return Ok(w);
        }
        op_proj(&mut c, t, k)
    })?;
    l.func_wrap("fumola", "index", |mut c: Caller<'_, MHost>, a: i64, i: i64| -> wasmtime::Result<i64> {
        if let Some(w) = c.data().index_fast(a, i) {
            return Ok(w);
        }
        op_index(&mut c, a, i)
    })?;
    l.func_wrap("fumola", "size", |mut c: Caller<'_, MHost>, a: i64| -> wasmtime::Result<i64> {
        if let Some(w) = c.data().size_fast(a) {
            return Ok(w);
        }
        op_size(&mut c, a)
    })?;
    l.func_wrap("fumola", "prim", |mut c: Caller<'_, MHost>, id: i32, a: i64| -> wasmtime::Result<i64> { op_prim(&mut c, id, a) })?;
    l.func_wrap("fumola", "prim2", |mut c: Caller<'_, MHost>, id: i32, a: i64, b: i64| -> wasmtime::Result<i64> { op_prim2(&mut c, id, a, b) })?;
    l.func_wrap("fumola", "prim3", |mut c: Caller<'_, MHost>, id: i32, a: i64, b: i64, x: i64| -> wasmtime::Result<i64> { op_prim3(&mut c, id, a, b, x) })?;
    l.func_wrap("fumola", "env", |mut c: Caller<'_, MHost>, k: i32| -> wasmtime::Result<i64> { op_env(&mut c, k) })?;
    l.func_wrap("fumola", "dset", |mut c: Caller<'_, MHost>, k: i32, v: i64| { op_dset(&mut c, k, v) })?;
    l.func_wrap("fumola", "deleg", |mut c: Caller<'_, MHost>, k: i32| -> wasmtime::Result<i64> { op_deleg(&mut c, k) })?;
    l.func_wrap("fumola", "closure", |mut c: Caller<'_, MHost>, k: i32| -> i64 { op_closure(&mut c, k) })?;
    l.func_wrap("fumola", "match", |mut c: Caller<'_, MHost>, k: i32, v: i64| -> i64 { op_match(&mut c, k, v) })?;
    l.func_wrap("fumola", "call", |mut c: Caller<'_, MHost>, f: i64, a: i64| -> wasmtime::Result<i64> { op_call(&mut c, f, a) })?;
    l.func_wrap("fumola", "bang", |mut c: Caller<'_, MHost>, a: i64| -> wasmtime::Result<i64> { op_bang(&mut c, a) })?;
    l.func_wrap("fumola", "isobj", |mut c: Caller<'_, MHost>, a: i64| -> i32 { op_isobj(&mut c, a) })?;
    l.func_wrap("fumola", "field", |mut c: Caller<'_, MHost>, a: i64, k: i32| -> wasmtime::Result<i64> { op_field(&mut c, a, k) })?;
    l.func_wrap("fumola", "dotm", |mut c: Caller<'_, MHost>, a: i64, k: i32| -> wasmtime::Result<i64> { op_dotm(&mut c, a, k) })?;
    l.func_wrap("fumola", "apush", |mut c: Caller<'_, MHost>, a: i64, v: i64| -> wasmtime::Result<i64> { op_apush(&mut c, a, v) })?;
    l.func_wrap("fumola", "isnull", |mut c: Caller<'_, MHost>, a: i64| -> i32 { op_isnull(&mut c, a) })?;
    l.func_wrap("fumola", "isopt", |mut c: Caller<'_, MHost>, a: i64| -> i32 { op_isopt(&mut c, a) })?;
    l.func_wrap("fumola", "unopt", |mut c: Caller<'_, MHost>, a: i64| -> wasmtime::Result<i64> {
        if let Some(w) = c.data().unopt_fast(a) {
            return Ok(w);
        }
        op_unopt(&mut c, a)
    })?;
    l.func_wrap("fumola", "primcall", |mut c: Caller<'_, MHost>, k: i32, a: i64| -> wasmtime::Result<i64> { op_primcall(&mut c, k, a) })?;
    l.func_wrap("fumola", "opt", |mut c: Caller<'_, MHost>, a: i64| -> i64 { op_opt(&mut c, a) })?;
    Ok(l)
}
