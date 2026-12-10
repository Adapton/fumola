//! The monolithic Wasm (^ticket(1005)): Fumola's runtime compiled to Wasm, with the compiler installed in it, and every
//! body the compiler makes linked into the same module ahead of time (tools/mono-link.py), so compiled code and the
//! runtime call each other directly, with no boundary between engines. Built for wasm32-wasip1 with its operations
//! exported (RUSTFLAGS=-Zexport-executable-symbols): the bodies import them as ("fumola", "fumola_<op>"), and the runtime
//! imports ("jitbodies", "jit_run"), which the linked dispatcher provides.
//!
//! A body is found, not compiled: on its second run, as in mixed mode, the compiler makes its text again (it does so
//! deterministically), and the text's hash (mixed::wat_hash) names it in the manifest (FUMOLA_MONO_MANIFEST, one hash
//! a line, the line number its id). A body not in the monolith stays interpreted. FUMOLA_JIT=0 runs it all interpreted,
//! the same module: the runtime as Wasm, for comparison. MVP: an error inside compiled code ends the run.
//!   fumola-mono eval <program> -i <files...>   (as fumola-eval and fumola-mixed)
use fumola_jit::mixed::{compile_body, wat_hash, Meta};
use fumola_jit::mixed_core::*;
use fumola_jit::rt::err;
use fumola_semantics::value::{Value, Value_};
use fumola_semantics::vm_jit::{Compiled, Machine};
use fumola_semantics::vm_types::{def::CtxId, Env, Interruption};
use fumola_syntax::ast::{Exp, Exp_, Function};
use fumola_syntax::shared::{FastClone, Share};
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

#[cfg(target_arch = "wasm32")]
#[link(wasm_import_module = "jitbodies")]
extern "C" {
    /// the linked dispatcher: run body `id`, by its `entry` with `arg` when `has_arg`, else by `run`
    fn jit_run(id: i32, has_arg: i32, arg: i64) -> i64;
    /// (^ticket(1007), dynamic linking) the host compiles a body's text into a module of its own, links it to this
    /// runtime's exports, sets it into the table jit_run calls through, and answers its id; -1 when it cannot. The
    /// static monolith's dispatcher answers -1 always.
    fn jit_compile(text: *const u8, len: usize) -> i32;
}
#[cfg(not(target_arch = "wasm32"))]
unsafe fn jit_run(_id: i32, _has_arg: i32, _arg: i64) -> i64 {
    panic!("the monolith runs only as Wasm")
}
#[cfg(not(target_arch = "wasm32"))]
unsafe fn jit_compile(_text: *const u8, _len: usize) -> i32 {
    -1
}

static mut HOST: *mut MHost = std::ptr::null_mut();
static mut MONO: *const Mono = std::ptr::null();

fn host() -> &'static mut MHost {
    // safety: set once in main before any run; Wasm is single-threaded
    unsafe { &mut *HOST }
}

const THRESHOLD: u32 = 2;
enum Entry {
    Seen(u32, Exp_),
    Refused(Exp_),
    Ready(Exp_, Rc<Meta>, i32),
}

pub struct Mono {
    manifest: HashMap<u64, i32>,
    /// (^ticket(1007)) FUMOLA_MONO_DYN=1: a body not in the manifest is compiled and linked while the program runs
    /// (jit_compile), once for each distinct text: after an edit, a body whose text is unchanged is found here, and only
    /// the changed ones are compiled again
    dynlink: bool,
    by_hash: RefCell<HashMap<u64, i32>>,
    linked: std::cell::Cell<usize>,
    reused: std::cell::Cell<usize>,
    link_us: std::cell::Cell<u64>,
    cache: RefCell<HashMap<usize, Entry>>,
    found: std::cell::Cell<usize>,
    missing: std::cell::Cell<usize>,
}

fn key(e: &Exp_) -> usize {
    let x: &Exp = &e.0;
    x as *const Exp as usize
}

impl Mono {
    /// the body's id in the monolith, once this is its second run; None to interpret it
    fn prepare(&self, body: &Exp_, func: Option<&Function>) -> Option<(Rc<Meta>, i32)> {
        let k = key(body);
        {
            let mut cache = self.cache.borrow_mut();
            match cache.get_mut(&k) {
                Some(Entry::Refused(_)) => return None,
                Some(Entry::Ready(_, m, id)) => return Some((m.clone(), *id)),
                Some(Entry::Seen(n, _)) if *n + 1 < THRESHOLD => {
                    *n += 1;
                    return None;
                }
                Some(Entry::Seen(..)) => {}
                None => {
                    cache.insert(k, Entry::Seen(1, body.clone()));
                    return None;
                }
            }
        }
        let t0 = std::time::Instant::now();
        let r = match compile_body(body, func) {
            Err(_) => {
                self.cache.borrow_mut().insert(k, Entry::Refused(body.clone()));
                None
            }
            Ok(b) => match self.find(&b.wat, &body.1) {
                None => {
                    self.missing.set(self.missing.get() + 1);
                    self.cache.borrow_mut().insert(k, Entry::Refused(body.clone()));
                    None
                }
                Some(id) => {
                    self.found.set(self.found.get() + 1);
                    host().stats.compiled += 1;
                    let m = Rc::new(b.meta);
                    self.cache.borrow_mut().insert(k, Entry::Ready(body.clone(), m.clone(), id));
                    Some((m, id))
                }
            },
        };
        COMPILE_US.with(|c| c.set(c.get() + t0.elapsed().as_micros() as u64));
        r
    }

    /// a body's id: in the manifest, else (dynamic linking) one linked before with the same text, else linked now
    fn find(&self, wat: &str, src: &dyn std::fmt::Debug) -> Option<i32> {
        let h = wat_hash(wat);
        if let Some(&id) = self.manifest.get(&h) {
            return Some(id);
        }
        if !self.dynlink {
            return None;
        }
        if let Some(&id) = self.by_hash.borrow().get(&h) {
            self.reused.set(self.reused.get() + 1);
            return Some(id);
        }
        let t0 = std::time::Instant::now();
        // safety: the host reads `len` bytes at `text` before it returns
        let id = unsafe { jit_compile(wat.as_ptr(), wat.len()) };
        self.link_us.set(self.link_us.get() + t0.elapsed().as_micros() as u64);
        if id < 0 {
            return None;
        }
        self.linked.set(self.linked.get() + 1);
        // FUMOLA_MONO_SHOW=1: each body linked, its whole text, so a run before an edit and one after can be diffed
        if std::env::var("FUMOLA_MONO_SHOW").is_ok() {
            eprintln!("BODY {:016x} BEGIN\n;; source {:?}\n{}\nBODY {:016x} END", h, src, wat, h);
        }
        self.by_hash.borrow_mut().insert(h, id);
        Some(id)
    }

    /// run body `id` in a frame of its own, as mixed_run's run_in does
    fn run(&self, id: i32, meta: Rc<Meta>, m: &mut dyn Machine, ctx: &CtxId, env: &Env, arg: Option<i64>, me: Option<(fumola_syntax::ast::Id, Value_)>) -> Result<Value_, Interruption> {
        let base = {
            let h = host();
            h.stats.runs += 1;
            h.frames.push(Frame { env: env.fast_clone(), ctx: ctx.clone(), meta, me });
            let mp: *mut (dyn Machine + '_) = m;
            // safety: popped below, before `m` goes out of scope
            h.mach.push(unsafe { std::mem::transmute::<*mut (dyn Machine + '_), *mut (dyn Machine + 'static)>(mp) });
            h.vals.len()
        };
        prof::enter(prof::WASM);
        // safety: the dispatcher is linked into this module
        let w = unsafe { jit_run(id, arg.is_some() as i32, arg.unwrap_or(0)) };
        prof::leave();
        let h = host();
        h.frames.pop();
        h.mach.pop();
        let out = h.dec(w);
        h.vals.truncate(base);
        Ok(out)
    }
}

impl Compiled for Mono {
    fn try_run(&self, m: &mut dyn Machine, ctx: &CtxId, env: &Env, body: &Exp_, func: Option<&Function>) -> Option<Result<Value_, Interruption>> {
        let (meta, id) = self.prepare(body, func)?;
        Some(self.run(id, meta, m, ctx, env, None, None))
    }
}

/// The operations' host inside the monolith: the state is global, the machine the innermost one, a compiled callee a
/// direct call through the dispatcher.
struct MonoCx;
impl Cx for MonoCx {
    fn h(&mut self) -> &mut MHost {
        host()
    }
    fn machine<R>(&mut self, cat: usize, f: impl FnOnce(&mut dyn Machine) -> Result<R, Interruption>) -> anyhow::Result<R> {
        let m = *host().mach.last().expect("a machine");
        prof::enter(cat);
        // safety: the machine outlives the body's run, which pushed it
        let r = f(unsafe { &mut *m });
        prof::leave();
        match r {
            Ok(v) => Ok(v),
            Err(i) => {
                host().pending = Some(i);
                err("interrupted in the machine")
            }
        }
    }
    fn call_compiled(&mut self, fv: &Value_, a: i64, av: &Value_) -> Option<anyhow::Result<i64>> {
        let cf = fumola_semantics::vm_jit::closure_parts(fv)?;
        // safety: set in main
        let mono: &Mono = unsafe { &*MONO };
        let (meta, id) = mono.prepare(&cf.0.content.exp, Some(&cf.0.content))?;
        let m = *host().mach.last().expect("a machine");
        let ctx = cf.0.ctx.clone();
        let r = if meta.entry {
            host().stats.direct += 1;
            host().stats.entries += 1;
            let env = cf.0.env.fast_clone();
            let me = cf.0.content.name.as_ref().map(|n| (n.0.id(), fv.fast_clone()));
            let a2 = {
                let h = host();
                let v = h.dec(a);
                h.enc(v)
            };
            mono.run(id, meta, unsafe { &mut *m }, &ctx, &env, Some(a2), me)
        } else {
            let env = fumola_semantics::vm_jit::bind_call(fv, av.fast_clone())?;
            host().stats.direct += 1;
            mono.run(id, meta, unsafe { &mut *m }, &ctx, &env, None, None)
        };
        Some(match r {
            Ok(v) => Ok(host().enc(v)),
            Err(i) => {
                host().pending = Some(i);
                err("interrupted in a compiled callee")
            }
        })
    }
}

/// MVP: an error inside compiled code ends the run (a trap would end it anyway: one module, no host to catch it)
fn ok(r: anyhow::Result<i64>) -> i64 {
    match r {
        Ok(w) => w,
        Err(e) => {
            eprintln!("fumola-mono: error in compiled code: {:#}; pending: {:?}", e, host().pending.take());
            std::process::exit(3)
        }
    }
}

#[no_mangle]
pub extern "C" fn fumola_bin(op: i32, a: i64, b: i64) -> i64 {
    ok(op_bin(&mut MonoCx, op, a, b))
}
#[no_mangle]
pub extern "C" fn fumola_rel(op: i32, a: i64, b: i64) -> i64 {
    ok(op_rel(&mut MonoCx, op, a, b))
}
#[no_mangle]
pub extern "C" fn fumola_tuple() -> i64 {
    op_tuple(&mut MonoCx)
}
#[no_mangle]
pub extern "C" fn fumola_array() -> i64 {
    op_array(&mut MonoCx)
}
#[no_mangle]
pub extern "C" fn fumola_push(b: i64, v: i64) -> i64 {
    ok(op_push(&mut MonoCx, b, v))
}
#[no_mangle]
pub extern "C" fn fumola_finish(b: i64) -> i64 {
    op_finish(&mut MonoCx, b)
}
// step 6: a tuple's field, as fumola_index
#[no_mangle]
pub extern "C" fn fumola_proj(t: i64, k: i32) -> i64 {
    if let Some(w) = host().proj_fast(t, k) {
        return w;
    }
    proj_slow(t, k)
}
#[inline(never)]
fn proj_slow(t: i64, k: i32) -> i64 {
    ok(op_proj(&mut MonoCx, t, k))
}
// step 5: the fast path inline here, the general path out of line, so wasm-opt can inline this export into the bodies
#[no_mangle]
pub extern "C" fn fumola_index(a: i64, i: i64) -> i64 {
    if let Some(w) = host().index_fast(a, i) {
        return w;
    }
    index_slow(a, i)
}
#[inline(never)]
fn index_slow(a: i64, i: i64) -> i64 {
    ok(op_index(&mut MonoCx, a, i))
}
#[no_mangle]
pub extern "C" fn fumola_size(a: i64) -> i64 {
    if let Some(w) = host().size_fast(a) {
        return w;
    }
    size_slow(a)
}
#[inline(never)]
fn size_slow(a: i64) -> i64 {
    ok(op_size(&mut MonoCx, a))
}
#[no_mangle]
pub extern "C" fn fumola_prim(id: i32, a: i64) -> i64 {
    ok(op_prim(&mut MonoCx, id, a))
}
#[no_mangle]
pub extern "C" fn fumola_prim2(id: i32, a: i64, b: i64) -> i64 {
    ok(op_prim2(&mut MonoCx, id, a, b))
}
#[no_mangle]
pub extern "C" fn fumola_prim3(id: i32, a: i64, b: i64, x: i64) -> i64 {
    ok(op_prim3(&mut MonoCx, id, a, b, x))
}
#[no_mangle]
pub extern "C" fn fumola_env(k: i32) -> i64 {
    ok(op_env(&mut MonoCx, k))
}
#[no_mangle]
pub extern "C" fn fumola_dset(k: i32, v: i64) {
    op_dset(&mut MonoCx, k, v)
}
#[no_mangle]
pub extern "C" fn fumola_deleg(k: i32) -> i64 {
    ok(op_deleg(&mut MonoCx, k))
}
#[no_mangle]
pub extern "C" fn fumola_closure(k: i32) -> i64 {
    op_closure(&mut MonoCx, k)
}
#[no_mangle]
pub extern "C" fn fumola_match(k: i32, v: i64) -> i64 {
    op_match(&mut MonoCx, k, v)
}
#[no_mangle]
pub extern "C" fn fumola_call(f: i64, a: i64) -> i64 {
    ok(op_call(&mut MonoCx, f, a))
}
#[no_mangle]
pub extern "C" fn fumola_bang(a: i64) -> i64 {
    ok(op_bang(&mut MonoCx, a))
}
#[no_mangle]
pub extern "C" fn fumola_isobj(a: i64) -> i32 {
    op_isobj(&mut MonoCx, a)
}
#[no_mangle]
pub extern "C" fn fumola_field(a: i64, k: i32) -> i64 {
    ok(op_field(&mut MonoCx, a, k))
}
#[no_mangle]
pub extern "C" fn fumola_dotm(a: i64, k: i32) -> i64 {
    ok(op_dotm(&mut MonoCx, a, k))
}
#[no_mangle]
pub extern "C" fn fumola_apush(a: i64, v: i64) -> i64 {
    ok(op_apush(&mut MonoCx, a, v))
}
#[no_mangle]
pub extern "C" fn fumola_isnull(a: i64) -> i32 {
    op_isnull(&mut MonoCx, a)
}
#[no_mangle]
pub extern "C" fn fumola_isopt(a: i64) -> i32 {
    op_isopt(&mut MonoCx, a)
}
#[no_mangle]
pub extern "C" fn fumola_unopt(a: i64) -> i64 {
    if let Some(w) = host().unopt_fast(a) {
        return w;
    }
    unopt_slow(a)
}
#[inline(never)]
fn unopt_slow(a: i64) -> i64 {
    ok(op_unopt(&mut MonoCx, a))
}
#[no_mangle]
pub extern "C" fn fumola_primcall(k: i32, a: i64) -> i64 {
    ok(op_primcall(&mut MonoCx, k, a))
}
#[no_mangle]
pub extern "C" fn fumola_opt(a: i64) -> i64 {
    op_opt(&mut MonoCx, a)
}

fn main() {
    let args: Vec<String> = std::env::args().skip(1).filter(|a| !a.starts_with("--log")).collect();
    let (prog, files) = match args.iter().position(|a| a == "eval") {
        Some(i) => {
            let prog = args.get(i + 1).cloned().expect("eval <program>");
            let files: Vec<String> = match args.iter().position(|a| a == "-i" || a == "--import") {
                Some(j) => args[j + 1..].to_vec(),
                None => vec![],
            };
            (prog, files)
        }
        None => panic!("usage: fumola-mono eval <program> -i <files...> [--edit <file> <from> <to>]"),
    };
    // (^ticket(1007)) --edit <file> <from> <to>: after the program runs, the module <file> is edited (each <from>
    // replaced by <to>) and the same program runs again in this process, with the bodies compiled so far
    let (files, edit) = match files.iter().position(|a| a == "--edit") {
        Some(j) => (files[..j].to_vec(), Some((files[j + 1].clone(), files[j + 2].clone(), files[j + 3].clone()))),
        None => (files, None),
    };
    let mut h = Box::new(MHost::new());
    unsafe { HOST = &mut *h };
    let mut state = fumola::state::State::empty();
    for path in files.iter() {
        let src = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {}", path, e));
        state.set_module(None, path.clone(), &src).unwrap_or_else(|e| panic!("{}: {:?}", path, e));
    }
    use fumola_semantics::vm_types::Active;
    if state.semantic_state.module_files().map.keys().any(|p| p.local_path.ends_with(fumola::prelude::PRELUDE_MODULE_SUFFIX)) {
        state.eval(&fumola::prelude::binding()).expect("the prelude");
    }
    let jit = std::env::var("FUMOLA_JIT").map(|v| v != "0").unwrap_or(true);
    let mono = if jit {
        let path = std::env::var("FUMOLA_MONO_MANIFEST").unwrap_or_else(|_| "manifest.txt".into());
        let text = if std::env::var("FUMOLA_MONO_DYN").map(|v| v != "0").unwrap_or(false) && std::fs::metadata(&path).is_err() {
            String::new()
        } else {
            std::fs::read_to_string(&path).unwrap_or_else(|e| panic!("the manifest {}: {}", path, e))
        };
        let manifest = text.lines().enumerate().filter_map(|(i, l)| u64::from_str_radix(l.trim(), 16).ok().map(|h| (h, i as i32))).collect();
        let dynlink = std::env::var("FUMOLA_MONO_DYN").map(|v| v != "0").unwrap_or(false);
        let m = Rc::new(Mono { manifest, dynlink, by_hash: Default::default(), linked: Default::default(), reused: Default::default(), link_us: Default::default(),
                               cache: RefCell::new(HashMap::new()), found: Default::default(), missing: Default::default() });
        unsafe { MONO = Rc::as_ptr(&m) };
        fumola_semantics::vm_jit::install(Some(m.clone()));
        Some(m)
    } else {
        None
    };
    let report = |m: &Option<Rc<Mono>>, label: &str, dt: std::time::Duration| {
        if let Some(m) = m {
            let st = &host().stats;
            eprintln!("{} found {} missing {} runs {} delegations {} calls {} direct {} entries {} apush {} in_place {} linked {} reused {} link_ms {:.1} in {:.1} ms",
                      label, m.found.get(), m.missing.get(), st.runs, st.delegations, st.calls, st.direct, st.entries, st.apush, st.apush_in_place,
                      m.linked.get(), m.reused.get(), m.link_us.get() as f64 / 1e3, dt.as_secs_f64() * 1e3);
        }
    };
    let run = |state: &mut fumola::state::State| {
        let t0 = std::time::Instant::now();
        let r = state.eval(&prog);
        let dt = t0.elapsed();
        match r {
            Ok(v) => {
                use fumola_semantics::format::ToDoc;
                for line in state.semantic_state.debug_print_out.iter() {
                    println!("{}", line.text.to_string())
                }
                state.semantic_state.debug_print_out.clear();
                println!("{}", fumola_semantics::format::format_(v.doc(), 80))
            }
            Err(e) => {
                println!("Error: {:?}", e);
                std::process::exit(1)
            }
        }
        dt
    };
    let dt = run(&mut state);
    report(&mono, "MONO", dt);
    if let Some((file, from, to)) = edit {
        let src = std::fs::read_to_string(&file).unwrap_or_else(|e| panic!("{}: {}", file, e));
        assert!(src.contains(&from), "--edit: {} does not contain {:?}", file, from);
        let edited = src.replace(&from, &to);
        state.set_module(None, file.clone(), &edited).unwrap_or_else(|e| panic!("{} edited: {:?}", file, e));
        if let Some(m) = &mono {
            m.linked.set(0);
            m.reused.set(0);
            m.link_us.set(0);
            m.found.set(0);
            m.missing.set(0);
        }
        let dt = run(&mut state);
        report(&mono, "MONO_EDITED", dt);
    }
    fumola_semantics::vm_jit::install(None);
}
