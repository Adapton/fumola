//! ^ticket(1005), the linking probe: what one runtime operation costs compiled code, three ways, the operation's body
//! the same source in all three (probe_core.rs):
//!   native: Rust calling the operation directly (no Wasm: the body alone);
//!   host:   a Wasm loop calling it as a wasmtime host import (as fumola_jit's compiled code does today);
//!   linked: the runtime compiled to Wasm (crates/fumola_rt_probe), the loop calling its exports Wasm to Wasm.
//! Three loops over n elements (pairs): read (index + proj), push (index + apush, in place), size.
//!   fumola-link-probe <fumola_rt_probe.wasm> [n] [passes] [rounds]
use fumola_jit::probe_core::{Rt, LOOPS_WAT};
use std::time::Instant;
use wasmtime::{Caller, Engine, Instance, Linker, Module, Store, TypedFunc};

fn main() {
    let args: Vec<String> = std::env::args().collect();
    let rt_path = args.get(1).expect("the runtime's .wasm");
    let n: i64 = args.get(2).and_then(|s| s.parse().ok()).unwrap_or(10000);
    let passes: usize = args.get(3).and_then(|s| s.parse().ok()).unwrap_or(50);
    let rounds: usize = args.get(4).and_then(|s| s.parse().ok()).unwrap_or(5);
    let engine = Engine::default();
    let loops = Module::new(&engine, LOOPS_WAT).expect("the loops");

    // host: the loops' imports are host functions over a native Rt
    let mut hs: Store<Rt> = Store::new(&engine, Rt::default());
    let mut hl: Linker<Rt> = Linker::new(&engine);
    hl.func_wrap("rt", "rt_mark", |mut c: Caller<'_, Rt>| c.data_mut().mark()).unwrap();
    hl.func_wrap("rt", "rt_reset", |mut c: Caller<'_, Rt>, m: i64| c.data_mut().reset(m)).unwrap();
    hl.func_wrap("rt", "rt_array", |mut c: Caller<'_, Rt>| c.data_mut().array()).unwrap();
    hl.func_wrap("rt", "rt_index", |mut c: Caller<'_, Rt>, a: i64, i: i64| c.data_mut().index(a, i)).unwrap();
    hl.func_wrap("rt", "rt_proj", |mut c: Caller<'_, Rt>, t: i64, k: i32| c.data_mut().proj(t, k)).unwrap();
    hl.func_wrap("rt", "rt_size", |mut c: Caller<'_, Rt>, a: i64| c.data_mut().size(a)).unwrap();
    hl.func_wrap("rt", "rt_apush", |mut c: Caller<'_, Rt>, a: i64, v: i64| c.data_mut().apush(a, v)).unwrap();
    let hi = hl.instantiate(&mut hs, &loops).expect("host loops");
    let h_input = hs.data_mut().input(n);

    // linked: the runtime as Wasm, its exports the loops' imports
    let rt_mod = Module::from_file(&engine, rt_path).expect("the runtime module");
    let mut ls: Store<()> = Store::new(&engine, ());
    let mut ll: Linker<()> = Linker::new(&engine);
    ll.define_unknown_imports_as_traps(&rt_mod).expect("stubs for the runtime's own imports");
    let rt: Instance = ll.instantiate(&mut ls, &rt_mod).expect("the runtime instance");
    ll.instance(&mut ls, "rt", rt).expect("the runtime's exports, as module rt");
    let li = ll.instantiate(&mut ls, &loops).expect("linked loops");
    let input: TypedFunc<i64, i64> = rt.get_typed_func(&mut ls, "rt_input").unwrap();
    let l_input = input.call(&mut ls, n).unwrap();

    // native: the same operations, called from Rust
    let mut nat = Rt::default();
    let n_input = nat.input(n);
    let native = |rt: &mut Rt, which: &str, a: i64| -> i64 {
        match which {
            "read" => {
                let m = rt.mark();
                let mut s = 0;
                for i in 0..n {
                    let x = rt.index(a, (i << 1) | 1);
                    s += rt.proj(x, 1) >> 1;
                }
                rt.reset(m);
                s
            }
            "push" => {
                let m = rt.mark();
                let mut acc = rt.array();
                for i in 0..n {
                    let x = rt.index(a, (i << 1) | 1);
                    acc = rt.apush(acc, x);
                }
                let r = rt.size(acc) >> 1;
                rt.reset(m);
                r
            }
            _ => (0..n).map(|_| rt.size(a) >> 1).sum(),
        }
    };

    let fns = ["read", "push", "size"];
    let mut res: Vec<(String, String, Vec<f64>, i64)> = vec![];
    for f in fns {
        for v in ["native", "host", "linked"] {
            res.push((f.into(), v.into(), vec![], 0));
        }
    }
    for _ in 0..rounds {
        for (fi, f) in fns.iter().enumerate() {
            let hf: TypedFunc<(i64, i64), i64> = hi.get_typed_func(&mut hs, f).unwrap();
            let lf: TypedFunc<(i64, i64), i64> = li.get_typed_func(&mut ls, f).unwrap();
            for (vi, v) in ["native", "host", "linked"].iter().enumerate() {
                let t = Instant::now();
                let mut out = 0;
                for _ in 0..passes {
                    out = match *v {
                        "native" => native(&mut nat, f, n_input),
                        "host" => hf.call(&mut hs, (h_input, n)).unwrap(),
                        _ => lf.call(&mut ls, (l_input, n)).unwrap(),
                    };
                }
                let ns = t.elapsed().as_nanos() as f64 / (passes as f64 * n as f64);
                let r = &mut res[fi * 3 + vi];
                r.2.push(ns);
                r.3 = out;
            }
        }
    }
    let med = |xs: &Vec<f64>| {
        let mut s = xs.clone();
        s.sort_by(|a, b| a.partial_cmp(b).unwrap());
        s[s.len() / 2]
    };
    println!("n={} passes={} rounds={} (ns per element, median over rounds; each element is 2 operations, size 1)", n, passes, rounds);
    for f in fns {
        let row: Vec<&(String, String, Vec<f64>, i64)> = res.iter().filter(|r| r.0 == f).collect();
        let agree = row.iter().all(|r| r.3 == row[0].3);
        let (na, ho, li) = (med(&row[0].2), med(&row[1].2), med(&row[2].2));
        println!(
            "{} native={:.1} host={:.1} linked={:.1} host_over_linked={:.2} linked_over_native={:.2} results_agree={} result={}",
            f, na, ho, li, ho / li, li / na, agree, row[0].3
        );
    }
}
