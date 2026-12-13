//! A thunk's environment: the bindings its body names, not every binding in scope.
//!
//! A thunk is compared, when a put meets one already under its name, by its closure: its body, its definition
//! context and its environment. With the whole environment in scope captured, a thunk changed whenever any binding in
//! scope changed, used by its body or not: a lazy merge sort's `cut(`CL) := thunk { balancedChunkRun(xs, best, ..) }`
//! was a new thunk, and ran again, whenever the run's right side changed, though its body never reads it (found by
//! Adapton/adapton-consensus, comparing Fumola's history with adapton-rs's and adapton-ml's, whose thunks are a
//! function and the arguments its body uses). Now a thunk captures only the bindings its body names, as Fumola's JIT
//! already made its thunks (`fumola_jit`'s `thunk`: the body's mentions among the bindings in scope).
//!
//! The names are a body's *mentions*: every variable occurrence (`Exp::Var`), every punned record field (`{ name }`,
//! an `ExpField` with no expression, which reads the variable `name`) and every unquoted name in a quotation (an
//! `IdPos` with `unquote`, which a quotation reads from the environment when it is closed), wherever they occur. A
//! mention of a name the body binds itself counts too, so this is the free variables or a few more: a closure keeps
//! at most a few bindings it does not need, which can only make two thunks differ, never make a body miss one it
//! reads. They are found once per body (the syntax tree, walked through its `Serialize` form, which covers every
//! syntactic form) and kept, by the body's address, with the body itself held so the address is never reused.

use crate::vm_types::Env;
use fumola_syntax::ast::{Exp_, Id};
use fumola_syntax::shared::Shared;
use std::cell::RefCell;
use std::collections::HashMap;
use std::rc::Rc;

thread_local! {
    static MENTIONS: RefCell<HashMap<usize, (Exp_, Rc<Vec<Id>>)>> = RefCell::new(HashMap::new());
}

fn collect(v: &serde_json::Value, out: &mut Vec<String>) {
    use serde_json::Value as J;
    match v {
        J::Object(m) => {
            for (k, x) in m.iter() {
                if k == "Var" {
                    strings(x, out);
                } else {
                    collect(x, out);
                }
            }
            // a punned record field, `{ name }` (an ExpField with no expression): it reads the variable `name`
            if m.contains_key("id") && m.get("exp") == Some(&J::Null) && m.contains_key("mut_") {
                if let Some(id) = m.get("id") {
                    strings(id, out);
                }
            }
            // an IdPos marked `unquote`: a name a quotation reads from the environment
            if m.get("unquote") == Some(&J::Bool(true)) {
                if let Some(id) = m.get("id") {
                    strings(id, out);
                }
            }
        }
        J::Array(xs) => xs.iter().for_each(|x| collect(x, out)),
        _ => {}
    }
}

// (every string inside a variable occurrence: its name; a source position's file name can come along, and only adds a
// name no binding has)
fn strings(v: &serde_json::Value, out: &mut Vec<String>) {
    use serde_json::Value as J;
    match v {
        J::String(s) => out.push(s.clone()),
        J::Array(xs) => xs.iter().for_each(|x| strings(x, out)),
        J::Object(m) => m.values().for_each(|x| strings(x, out)),
        _ => {}
    }
}

/// The names `body` mentions, each once (found once per body, then kept).
pub fn mentions(body: &Exp_) -> Rc<Vec<Id>> {
    let key = Shared::as_ptr(body) as usize;
    if let Some(m) = MENTIONS.with(|c| c.borrow().get(&key).map(|(_, m)| m.clone())) {
        return m;
    }
    let mut names = vec![];
    if let Ok(j) = serde_json::to_value(body) {
        collect(&j, &mut names);
    }
    names.sort();
    names.dedup();
    let m = Rc::new(names.into_iter().map(Id::new).collect::<Vec<_>>());
    MENTIONS.with(|c| c.borrow_mut().insert(key, (body.clone(), m.clone())));
    m
}

/// The part of `env` that `body` names: the environment a thunk of `body` captures.
pub fn restrict(env: &Env, body: &Exp_) -> Env {
    let mut out = Env::new();
    for id in mentions(body).iter() {
        if let Some(v) = env.get(id) {
            out.insert(id.clone(), v.clone());
        }
    }
    out
}
