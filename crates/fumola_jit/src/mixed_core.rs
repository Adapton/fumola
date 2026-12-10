//! The runtime's side of compiled code (^ticket(1004), ^ticket(1005)), free of wasmtime: the state a compiled body runs
//! against (its frame, the value slots), the profiler, and every operation compiled code imports, written once over
//! `Cx`, which says how to reach the state and the machine. mixed_run.rs implements `Cx` for wasmtime's `Caller` (each
//! operation a host import, as before); fumola_mono implements it inside the monolithic Wasm, where the operations are
//! the runtime's own exports and a compiled body is a direct call.
#![allow(clippy::all)]
use crate::mixed::Meta;
use crate::rt::{arr, array, bin, err, prim_parts, rel, SMALL};
use fumola_semantics::value::{Closed, ClosedFunction, Value, Value_};
use fumola_semantics::vm_jit::Machine;
use fumola_semantics::vm_types::{def::CtxId, Env, Interruption};
use fumola_syntax::shared::{FastClone, Share, Shared};
use im_rc::Vector;
use num_bigint::BigUint;
use num_traits::ToPrimitive;
use std::collections::HashMap;
use std::rc::Rc;

/// What an operation needs from where it runs.
pub trait Cx {
    /// the state
    fn h(&mut self) -> &mut MHost;
    /// call the innermost machine, counted as `cat` (prof); an interruption is kept in `pending`, and an error returned
    fn machine<R>(&mut self, cat: usize, f: impl FnOnce(&mut dyn Machine) -> Result<R, Interruption>) -> anyhow::Result<R>;
    /// a call of a compiled closure, run without the machine if this host can: `None` to call it through the machine
    fn call_compiled(&mut self, fv: &Value_, a: i64, av: &Value_) -> Option<anyhow::Result<i64>>;
}

pub struct Frame {
    pub env: Env,
    pub ctx: CtxId,
    pub meta: Rc<Meta>,
    /// a closure called by its `entry`: its own name and value, which its environment does not bind
    pub me: Option<(fumola_syntax::ast::Id, Value_)>,
}

pub struct MHost {
    pub vals: Vec<Value_>,
    pub frames: Vec<Frame>,
    pub mach: Vec<*mut (dyn Machine + 'static)>,
    pub scratch: Vec<(usize, i64)>,
    pub pending: Option<Interruption>,
    /// the compiler that owns this store (set once it is made)
    pub jit: *const (),
    /// definitions resolved by the machine, by context and name
    pub defs: HashMap<(CtxId, fumola_syntax::ast::Id), Value_>,
    /// a module's members, by the module value's address (kept alive here) and the member's name
    pub members: HashMap<(usize, fumola_syntax::ast::Id), (Value_, Value_)>,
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
    /// empty: slot 0 holds unit and slot 1 false, as the words 0 and 4 name them; true is the word 2 (no slot)
    ///
    /// Words (^ticket(1005), direct handles): a small Nat is odd, (k << 1) | 1; unit 0, true 2, false 4; a value in a
    /// slot is slot << 2; a value borrowed from a container that outlives the compiled run is (address << 2) | 2. The
    /// compiled code sees only the fixed words (it tests 2 for true, odd for a number), so it does not change.
    pub fn new() -> MHost {
        MHost { vals: vec![Value::Unit.share(), Value::Bool(false).share()], frames: vec![], mach: vec![], scratch: vec![], pending: None, jit: std::ptr::null(), defs: HashMap::new(), members: HashMap::new(), stats: Stats::default() }
    }
    pub fn enc(&mut self, v: Value_) -> i64 {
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
        ((self.vals.len() - 1) << 2) as i64
    }
    /// a value's word without a slot of its own: a small value's fixed word, else its address, borrowed (step 4); the
    /// caller guarantees something else keeps it alive for the run (its container)
    pub fn borrow(&mut self, v: &Value_) -> i64 {
        if crate::mixed::steps() < 4 {
            return self.enc(v.clone());
        }
        Self::word_of(v)
    }
    /// a value as a word with no reference of its own: a small number or a fixed word as itself, anything else as its
    /// borrowed address (step 4)
    #[inline(always)]
    pub fn word_of(v: &Value_) -> i64 {
        match &**v {
            Value::Nat(n) => {
                if let Some(k) = n.to_u64() {
                    if k < SMALL {
                        return ((k << 1) | 1) as i64;
                    }
                }
            }
            Value::Unit => return 0,
            Value::Bool(true) => return 2,
            Value::Bool(false) => return 4,
            _ => {}
        }
        // widened before the shift: on wasm32 a usize is 32 bits, and an address past 1 GB lost its top bits
        ((((Shared::as_ptr(v) as usize) as u64) << 2) | 2) as i64
    }
    /// Step 5 (rung 3 step 2, arrays in a fixed layout): an array's element read with no slot, no clone and no error
    /// machinery, small enough for wasm-opt to inline into compiled bodies in the monolith, where it is a few loads.
    /// None sends the caller to the general path (an index that is not a small number, out of bounds, not an array,
    /// steps below 5, or profiling on).
    #[inline(always)]
    pub fn index_fast(&self, a: i64, i: i64) -> Option<i64> {
        if i & 1 == 0 || a & 1 == 1 || crate::mixed::steps() < 5 || prof::on() {
            return None;
        }
        match self.val(a) {
            Value::Array(_, vs) => vs.get((i >> 1) as usize).map(Self::word_of),
            _ => None,
        }
    }
    /// Step 5: an array's size, as `index_fast`
    #[inline(always)]
    pub fn size_fast(&self, a: i64) -> Option<i64> {
        if a & 1 == 1 || crate::mixed::steps() < 5 || prof::on() {
            return None;
        }
        match self.val(a) {
            Value::Array(_, vs) if (vs.len() as u64) < SMALL => Some((((vs.len() as u64) << 1) | 1) as i64),
            _ => None,
        }
    }
    /// Step 6 (rung 3 step 2, tuples inline): a tuple's field read as `index_fast` reads an element: the fields sit
    /// inside the tuple's value (up to four), so in the monolith this is a tag test, a length test and a load.
    #[inline(always)]
    pub fn proj_fast(&self, t: i64, k: i32) -> Option<i64> {
        if t & 1 == 1 || crate::mixed::steps() < 6 || prof::on() {
            return None;
        }
        match self.val(t) {
            Value::Tuple(vs) => vs.get(k as usize).map(Self::word_of),
            _ => None,
        }
    }
    /// Step 6: an option's content, as `proj_fast`
    #[inline(always)]
    pub fn unopt_fast(&self, a: i64) -> Option<i64> {
        if a & 1 == 1 || a <= 4 || crate::mixed::steps() < 6 || prof::on() {
            return None;
        }
        match self.val(a) {
            Value::Option(v) => Some(Self::word_of(v)),
            _ => None,
        }
    }
    /// whether a word is a borrowed address
    pub fn is_ptr(w: i64) -> bool {
        w & 3 == 2 && w != 2
    }
    /// the slot a word names (a word that is neither a number, a fixed word nor a borrowed address)
    pub fn slot(w: i64) -> usize {
        (w >> 2) as usize
    }
    /// the value a heap word names, without a reference of its own
    pub fn val(&self, w: i64) -> &Value {
        if Self::is_ptr(w) {
            // safety: a borrowed word's value is kept alive by its container for the run (see `borrow`)
            unsafe { &*(((w as u64) >> 2) as usize as *const Value) }
        } else {
            &self.vals[Self::slot(w)]
        }
    }
    pub fn dec(&self, w: i64) -> Value_ {
        if w & 1 == 1 {
            Value::Nat(BigUint::from((w >> 1) as u64)).share()
        } else if w == 0 {
            Value::Unit.share()
        } else if w == 2 {
            Value::Bool(true).share()
        } else if Self::is_ptr(w) {
            // safety: as `val`
            unsafe { Shared::clone_from_ptr(((w as u64) >> 2) as usize as *const Value) }
        } else {
            self.vals[Self::slot(w)].clone()
        }
    }
    pub fn frame(&self) -> &Frame {
        self.frames.last().expect("a compiled body's frame")
    }
    /// the environment for a hand-over or a closure: the body's, with the compiled scope's variables set
    pub fn scoped_env(&mut self) -> Env {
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
    #[inline(always)]
    pub fn on() -> bool {
        ON.load(std::sync::atomic::Ordering::Relaxed)
    }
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


// ---- the operations (one per import, in the linker's order; `call` at the end)
pub fn op_bin<C: Cx>(c: &mut C, op: i32, a: i64, b: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 0); // bin
        let h = c.h();
        let r = bin(op, &h.dec(a), &h.dec(b))?;
        Ok(h.enc(r))
}


pub fn op_rel<C: Cx>(c: &mut C, op: i32, a: i64, b: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 1); // rel
        let h = c.h();
        Ok(if rel(op, &h.dec(a), &h.dec(b))? { 2 } else { 4 })
}


pub fn op_tuple<C: Cx>(c: &mut C) -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 2); // tuple
        let h = c.h();
        h.vals.push(Value::Tuple(fumola_semantics::value::Tup::new()).share());
        ((h.vals.len() - 1) << 2) as i64
}


pub fn op_array<C: Cx>(c: &mut C) -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 3); // array
        let h = c.h();
        h.vals.push(arr(fumola_semantics::arr::Arr::new()));
        ((h.vals.len() - 1) << 2) as i64
}


pub fn op_push<C: Cx>(c: &mut C, b: i64, v: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 4); // push
        let h = c.h();
        let x = h.dec(v);
        let i = MHost::slot(b);
        // the builder's own slot: in place when no one else holds the value
        let unit = h.vals[0].clone();
        let mut cur = std::mem::replace(&mut h.vals[i], unit);
        let done = match Shared::get_mut(&mut cur) {
            Some(Value::Tuple(vs)) => {
                vs.push(x.clone());
                true
            }
            Some(Value::Array(_, vs)) => {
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
                vs.push(x);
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
}


pub fn op_finish<C: Cx>(c: &mut C, b: i64) -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 5); /* finish */ b
}


pub fn op_proj<C: Cx>(c: &mut C, t: i64, k: i32) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 6); // proj
        let h = c.h();
        let x: *const Value_ = match h.val(t) {
            Value::Tuple(vs) => vs.get(k as usize).ok_or_else(|| anyhow::Error::msg("a projection past the tuple"))?,
            _ => return err("a projection of something but a tuple"),
        };
        // safety: the element lives in its tuple, which outlives this call; `borrow` reads it before anything changes
        Ok(h.borrow(unsafe { &*x }))
}


pub fn op_index<C: Cx>(c: &mut C, a: i64, i: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 7); // index
        let h = c.h();
        let k = if i & 1 == 1 {
            (i >> 1) as usize
        } else {
            match &*h.dec(i) {
                Value::Nat(n) => n.to_usize().unwrap_or(usize::MAX),
                _ => return err("an index that is not a Nat"),
            }
        };
        let x: *const Value_ = match h.val(a) {
            Value::Array(_, vs) => vs.get(k).ok_or_else(|| anyhow::Error::msg("IndexOutOfBounds"))?,
            _ => return err("an index into something but an array"),
        };
        // safety: as op_proj's
        Ok(h.borrow(unsafe { &*x }))
}


pub fn op_size<C: Cx>(c: &mut C, a: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 8); // size
        let h = c.h();
        let n = match h.val(a) {
            Value::Array(_, vs) => vs.len(),
            _ => array(&h.dec(a))?.len(),
        };
        if (n as u64) < SMALL {
            return Ok((((n as u64) << 1) | 1) as i64);
        }
        Ok(h.enc(Value::Nat(BigUint::from(n)).share()))
}


pub fn op_prim<C: Cx>(c: &mut C, id: i32, a: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 9); // prim
        let h = c.h();
        let meta = h.frame().meta.clone();
        let name = &meta.prims[id as usize];
        let parts: Vec<Value_> = match &*h.dec(a) {
            Value::Tuple(vs) => vs.iter().cloned().collect(),
            _ => vec![h.dec(a)],
        };
        let r = prim_parts(name, &parts)?;
        Ok(h.enc(r))
}


pub fn op_prim2<C: Cx>(c: &mut C, id: i32, a: i64, b: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 10); // prim2
        let h = c.h();
        let meta = h.frame().meta.clone();
        let name = &meta.prims[id as usize];
        let r = prim_parts(name, &[h.dec(a), h.dec(b)])?;
        Ok(h.enc(r))
}


pub fn op_prim3<C: Cx>(c: &mut C, id: i32, a: i64, b: i64, x: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 11); // prim3
        let h = c.h();
        let meta = h.frame().meta.clone();
        let name = &meta.prims[id as usize];
        let r = prim_parts(name, &[h.dec(a), h.dec(b), h.dec(x)])?;
        Ok(h.enc(r))
}


pub fn op_env<C: Cx>(c: &mut C, k: i32) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 12); // env
        let (id, ctx, found) = {
            let h = c.h();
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
                let cached = c.h().defs.get(&(ctx.clone(), id.clone())).cloned();
                match cached {
                    Some(v) => v,
                    None => {
                        c.h().stats.defs_resolved += 1;
                        let v = c.machine(prof::VAR, |m| m.var(&ctx, &id))?;
                        c.h().defs.insert((ctx, id), v.fast_clone());
                        v
                    }
                }
            }
        };
        Ok(c.h().enc(v))
}


pub fn op_dset<C: Cx>(c: &mut C, k: i32, v: i64) {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 13); // dset
        c.h().scratch.push((k as usize, v));
}


pub fn op_deleg<C: Cx>(c: &mut C, k: i32) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 14); // deleg
        let (env, ctx, node) = {
            let h = c.h();
            h.stats.delegations += 1;
            let kind = h.frame().meta.kinds[k as usize].clone();
            *h.stats.by_kind.entry(kind).or_insert(0) += 1;
            let env = h.scoped_env();
            (env, h.frame().ctx.clone(), h.frame().meta.nodes[k as usize].clone())
        };
        let v = c.machine(prof::DELEG, |m| m.eval(&ctx, env, &node))?;
        Ok(c.h().enc(v))
}


pub fn op_closure<C: Cx>(c: &mut C, k: i32) -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 15); // closure
        let h = c.h();
        let env = h.scoped_env();
        let f = h.frame().meta.funcs[k as usize].clone();
        let v = Value::Function(ClosedFunction(Closed { ctx: h.frame().ctx.clone(), env, content: f })).share();
        h.enc(v)
}


pub fn op_match<C: Cx>(c: &mut C, k: i32, v: i64) -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 16); // match
        let h = c.h();
        let (pat, names) = h.frame().meta.pats[k as usize].clone();
        match fumola_semantics::vm_match::pattern_matches(Env::new(), &pat.0, h.dec(v)) {
            None => -2,
            Some(env) => {
                let vs: fumola_semantics::value::Tup = names.iter().map(|n| env.get(n).cloned().unwrap_or_else(|| Value::Unit.share())).collect();
                h.enc(Value::Tuple(vs).share())
            }
        }
}


pub fn op_bang<C: Cx>(c: &mut C, a: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 18); // bang
        let h = c.h();
        let v = match &*h.dec(a) {
            Value::Option(v) => v.fast_clone(),
            Value::Null => return err("`!` of null in compiled code (the machine would leave for the enclosing `do ?`)"),
            _ => return err("`!` of something but an option"),
        };
        Ok(h.enc(v))
}


pub fn op_isobj<C: Cx>(c: &mut C, a: i64) -> i32 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 19); // isobj
        (a & 1 == 0 && a > 4 && matches!(c.h().val(a), Value::Object(_))) as i32
}


pub fn op_field<C: Cx>(c: &mut C, a: i64, k: i32) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 20); // field
        let h = c.h();
        let id = h.frame().meta.ids[k as usize].clone();
        let x: *const Value_ = match h.val(a) {
            Value::Object(fs) => match fs.get(&id) {
                Some(f) => &f.val,
                None => return err("a record without that field"),
            },
            _ => return err("a field of something but a record"),
        };
        // safety: as op_proj's
        Ok(h.borrow(unsafe { &*x }))
}


pub fn op_dotm<C: Cx>(c: &mut C, a: i64, k: i32) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 21); // dotm
        let (obj, field) = {
            let h = c.h();
            (h.dec(a), h.frame().meta.fields[k as usize].clone())
        };
        let is_module = matches!(&*obj, Value::Module(_));
        let key = (&*obj as *const Value as usize, field.0.clone());
        if is_module {
            if let Some((_, v)) = c.h().members.get(&key) {
                let v = v.fast_clone();
                return Ok(c.h().enc(v));
            }
        }
        c.h().stats.dots += 1;
        let v = c.machine(prof::DOT, |m| m.dot(obj.fast_clone(), &field))?;
        if is_module {
            c.h().members.insert(key, (obj, v.fast_clone()));
        }
        Ok(c.h().enc(v))
}
// `prim "arrayPushBack" (a, v)` where the compiler found `a` owned (mixed.rs `reads`): no Wasm local but this
    // one holds its handle, so when the runtime holds no other reference either, push in place, in the same slot

pub fn op_apush<C: Cx>(c: &mut C, a: i64, v: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 22); // apush
        let h = c.h();
        let x = h.dec(v);
        h.stats.apush += 1;
        if a & 3 == 0 && a > 4 {
            let i = MHost::slot(a);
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
}


pub fn op_isnull<C: Cx>(c: &mut C, a: i64) -> i32 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 25); // isnull
        let h = c.h();
        (a & 1 == 0 && a > 4 && matches!(h.val(a), Value::Null)) as i32
}


pub fn op_isopt<C: Cx>(c: &mut C, a: i64) -> i32 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 26); // isopt
        let h = c.h();
        (a & 1 == 0 && a > 4 && matches!(h.val(a), Value::Option(_))) as i32
}


pub fn op_unopt<C: Cx>(c: &mut C, a: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 27); // unopt
        let h = c.h();
        let x: *const Value_ = match h.val(a) {
            Value::Option(v) => v,
            _ => return err("`?p` against something but an option"),
        };
        // safety: as op_proj's
        Ok(h.borrow(unsafe { &*x }))
}


pub fn op_primcall<C: Cx>(c: &mut C, k: i32, a: i64) -> anyhow::Result<i64> {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 23); // primcall
        let (f, arg) = {
            let h = c.h();
            h.stats.primcalls += 1;
            (Value::PrimFunction(h.frame().meta.primfs[k as usize].clone()).share(), h.dec(a))
        };
        let v = c.machine(prof::PRIMCALL, |m| m.call(f, arg))?;
        Ok(c.h().enc(v))
}


pub fn op_opt<C: Cx>(c: &mut C, a: i64) -> i64 {
        let _g = prof::Guard::new(prof::IMPORT_BASE + 24); // opt
        let h = c.h();
        let v = Value::Option(h.dec(a)).share();
        h.enc(v)
}


pub fn op_call<C: Cx>(c: &mut C, f: i64, a: i64) -> anyhow::Result<i64> {
    let _g = prof::Guard::new(prof::IMPORT_BASE + 17); // call
    let (fv, av) = {
        let h = c.h();
        h.stats.calls += 1;
        (h.dec(f), h.dec(a))
    };
    if let Some(r) = c.call_compiled(&fv, a, &av) {
        return r;
    }
    let v = c.machine(prof::MCALL, |m| m.call(fv, av))?;
    Ok(c.h().enc(v))
}
