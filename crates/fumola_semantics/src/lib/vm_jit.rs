//! A hook for compiled code (^ticket(1004), M4; docs/wasm-compiler.md): the machine runs a thunk's body or a
//! closure's body as compiled code when a compiler installed here has it, and interprets it otherwise.
//!
//! The machine stays in charge, as it does for `do big` (`vm_big.rs`): the graph, every adapton bracket and every
//! form the compiler does not cover keep their one implementation here. Compiled code reaches them through
//! [`Machine`]: it hands an expression back to be evaluated in place, against a watermark, as `vm_big`'s `delegate`
//! does, or a call to be made.
//!
//! Nothing changes when no compiler is installed: [`try_run`] answers `None` at the cost of one thread-local read.

use crate::value::{Value, Value_};
use crate::vm_types::{def::CtxId, Active, Cont, Env, Interruption};
use fumola_syntax::ast::Exp_;
use fumola_syntax::shared::FastClone;
use std::cell::RefCell;
use std::rc::Rc;

/// What compiled code may ask of the machine while it runs.
pub trait Machine {
    /// Evaluate `e` in `env` and `ctx`, interpreted, to its value (un-dereferenced, as `vm_big` leaves it).
    fn eval(&mut self, ctx: &CtxId, env: Env, e: &Exp_) -> Result<Value_, Interruption>;
    /// Call a function value with its argument, as the machine's `Call` does (a compiled callee runs compiled).
    fn call(&mut self, f: Value_, arg: Value_) -> Result<Value_, Interruption>;
    /// The context the machine is running in.
    fn ctx(&mut self) -> CtxId;
    /// A variable not in the environment, resolved as the machine's `var_step` resolves it: a definition of the
    /// context (a module's top-level name, for one).
    fn var(&mut self, ctx: &CtxId, x: &fumola_syntax::ast::Id) -> Result<Value_, Interruption>;
    /// `obj.field`, as the machine's `Dot` frame takes it (a module's member, an array's method, a record's field).
    fn dot(&mut self, obj: Value_, field: &fumola_syntax::ast::Id_) -> Result<Value_, Interruption>;
}

/// A compiler, installed for the thread.
pub trait Compiled {
    /// Run `body` in `env` as compiled code, if there is (or now is) compiled code for it; `None` to interpret it.
    /// `func` is the closure's function when the body is one's (its name and parameters), `None` for a thunk's.
    fn try_run(
        &self,
        m: &mut dyn Machine,
        ctx: &CtxId,
        env: &Env,
        body: &Exp_,
        func: Option<&fumola_syntax::ast::Function>,
    ) -> Option<Result<Value_, Interruption>>;
}

thread_local! {
    static COMPILED: RefCell<Option<Rc<dyn Compiled>>> = RefCell::new(None);
}

thread_local! {
    static CLOCK_HOOK: std::cell::Cell<Option<fn()>> = std::cell::Cell::new(None);
}

/// For a profiler: a function called each time the program reads the clock (`prim "clockMicros"`), so it can cut its
/// own counts where the program cuts its timings.
pub fn set_clock_hook(f: Option<fn()>) {
    CLOCK_HOOK.with(|h| h.set(f));
}

pub(crate) fn clock_tick() {
    if let Some(f) = CLOCK_HOOK.with(|h| h.get()) {
        f()
    }
}

/// Install a compiler for this thread (None to remove it).
pub fn install(c: Option<Rc<dyn Compiled>>) {
    COMPILED.with(|h| *h.borrow_mut() = c);
}

struct Mach<'a, A: Active>(&'a mut A);

impl<'a, A: Active> Machine for Mach<'a, A> {
    fn eval(&mut self, ctx: &CtxId, env: Env, e: &Exp_) -> Result<Value_, Interruption> {
        let a = &mut *self.0;
        let (env0, ctx0, cont0) = (a.env().fast_clone(), a.defs().active_ctx.clone(), a.cont().clone());
        let src0 = a.cont_source().clone();
        let watermark = a.stack().len();
        *a.env() = env;
        a.defs().active_ctx = ctx.clone();
        crate::vm_step::exp_cont(a, e)?;
        let r = crate::vm_big::run_to_pub(a, watermark);
        *a.env() = env0;
        a.defs().active_ctx = ctx0;
        *a.cont() = cont0;
        *a.cont_source() = src0;
        r
    }
    fn call(&mut self, f: Value_, arg: Value_) -> Result<Value_, Interruption> {
        let a = &mut *self.0;
        let (env0, ctx0, cont0) = (a.env().fast_clone(), a.defs().active_ctx.clone(), a.cont().clone());
        let src0 = a.cont_source().clone();
        let watermark = a.stack().len();
        let r = match crate::vm_stack_cont::call_cont(a, f, None, arg) {
            Ok(_) => crate::vm_big::run_to_pub(a, watermark),
            Err(e) => Err(e),
        };
        *a.env() = env0;
        a.defs().active_ctx = ctx0;
        *a.cont() = cont0;
        *a.cont_source() = src0;
        r
    }
    fn ctx(&mut self) -> CtxId {
        self.0.defs().active_ctx.clone()
    }
    fn dot(&mut self, obj: Value_, field: &fumola_syntax::ast::Id_) -> Result<Value_, Interruption> {
        let a = &mut *self.0;
        let (env0, ctx0, cont0) = (a.env().fast_clone(), a.defs().active_ctx.clone(), a.cont().clone());
        let src0 = a.cont_source().clone();
        let watermark = a.stack().len();
        a.stack().push_front(crate::vm_types::stack::Frame {
            context: ctx0.clone(),
            env: env0.fast_clone(),
            cont: crate::vm_types::stack::FrameCont::Dot(field.clone()),
            cont_prim_type: None,
            source: fumola_syntax::ast::Source::Evaluation,
        });
        *a.cont() = Cont::Value_(obj);
        let r = crate::vm_big::run_to_pub(a, watermark);
        *a.env() = env0;
        a.defs().active_ctx = ctx0;
        *a.cont() = cont0;
        *a.cont_source() = src0;
        r
    }
    fn var(&mut self, ctx: &CtxId, x: &fumola_syntax::ast::Id) -> Result<Value_, Interruption> {
        let fd = crate::vm_def::resolve_def(self.0.defs(), ctx, false, x)?;
        crate::vm_def::def_as_value(self.0.defs(), x, &fd.def)
    }
}

/// Called by the machine where a body is about to be interpreted: the installed compiler's answer, if any.
pub(crate) fn try_run<A: Active>(
    active: &mut A,
    ctx: &CtxId,
    env: &Env,
    body: &Exp_,
    func: Option<&fumola_syntax::ast::Function>,
) -> Option<Result<Value_, Interruption>> {
    let c = COMPILED.with(|h| h.borrow().as_ref().map(|c| c.clone()))?;
    let mut m = Mach(active);
    c.try_run(&mut m, ctx, env, body, func)
}

/// A closure's body, bound as `call_function` binds it, run compiled; `None` when it is not compiled.
pub(crate) fn try_call<A: Active>(
    active: &mut A,
    value: &Value_,
    cf: &crate::value::ClosedFunction,
    env: &Env,
) -> Option<Result<Value_, Interruption>> {
    let _ = value;
    try_run(active, &cf.0.ctx, env, &cf.0.content.exp, Some(&cf.0.content))
}

/// For a compiler: whether a value is a closure, and its parts.
pub fn closure_parts(v: &Value_) -> Option<&crate::value::ClosedFunction> {
    match &**v {
        Value::Function(cf) => Some(cf),
        _ => None,
    }
}

/// For a compiler: the bindings a closure's call makes (its parameter pattern against the argument, and its own name
/// for recursion), as `call_function` makes them; `None` on a mismatch.
pub fn bind_call(f: &Value_, arg: Value_) -> Option<Env> {
    let cf = closure_parts(f)?;
    let mut env = crate::vm_match::pattern_matches(cf.0.env.fast_clone(), &cf.0.content.input.0, arg)?;
    if let Some(n) = cf.0.content.name.fast_clone() {
        env.insert(n.0.id(), f.fast_clone());
    }
    Some(env)
}

/// For a compiler: run the machine (whose cont now holds a value) on as `Cont::Value_`.
pub fn value_cont(v: Value_) -> Cont {
    Cont::Value_(v)
}
