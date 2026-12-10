//! The `fumola` CLI's `eval` with the compiler installed (^ticket(1004), M4): the same command line as the bench
//! uses (`--log-warn eval <program> -i <files...>`), the same imports and prelude, the value printed as the CLI
//! prints it. FUMOLA_JIT=0 runs it interpreted, for the comparison; the compiler's counts go to stderr.
fn main() {
    // the interpreter recurses deeply on long lists: run on a thread with a big stack, as the tests do
    let t = std::thread::Builder::new().stack_size(2 << 30).spawn(run).expect("a thread");
    if t.join().is_err() {
        std::process::exit(2)
    }
}

fn run() {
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
        None => panic!("usage: fumola-mixed eval <program> -i <files...>"),
    };
    let mut state = fumola::state::State::empty();
    for path in files.iter() {
        let src = std::fs::read_to_string(path).unwrap_or_else(|e| panic!("{}: {}", path, e));
        state.set_module(None, path.clone(), &src).unwrap_or_else(|e| panic!("{}: {:?}", path, e));
    }
    use fumola_semantics::vm_types::Active;
    let prelude = state
        .semantic_state
        .module_files()
        .map
        .keys()
        .any(|p| p.local_path.ends_with(fumola::prelude::PRELUDE_MODULE_SUFFIX));
    if prelude {
        state.eval(&fumola::prelude::binding()).expect("the prelude");
    }
    let jit = std::env::var("FUMOLA_JIT").map(|v| v != "0").unwrap_or(true);
    let j = if jit {
        let j = fumola_jit::mixed_run::Jit::new().expect("the compiler");
        fumola_semantics::vm_jit::install(Some(j.clone()));
        Some(j)
    } else {
        None
    };
    // FUMOLA_JIT_PROF=1: self time by what runs (interpreted, Wasm, imports, each kind of call into the machine),
    // cut at every clock read; works interpreted too (all of it is then "interp")
    let profile = std::env::var("FUMOLA_JIT_PROF").map(|v| v == "1").unwrap_or(false);
    if profile {
        fumola_jit::mixed_run::prof::start();
    }
    let t0 = std::time::Instant::now();
    let r = state.eval(&prog);
    let dt = t0.elapsed();
    fumola_semantics::vm_jit::install(None);
    match r {
        Ok(v) => {
            use fumola_semantics::format::ToDoc;
            for line in state.semantic_state.debug_print_out.iter() {
                println!("{}", line.text.to_string())
            }
            println!("{}", fumola_semantics::format::format_(v.doc(), 80))
        }
        Err(e) => {
            println!("Error: {:?}", e);
            std::process::exit(1)
        }
    }
    if profile {
        eprintln!("{}", fumola_jit::mixed_run::prof::report().unwrap_or_default());
        eprintln!("{}", fumola_jit::mixed_run::prof::snaps().unwrap_or_default());
    }
    if let Some(j) = j {
        let st = j.stats();
        let mut kinds: Vec<(String, usize)> = st.by_kind.clone().into_iter().collect();
        kinds.sort_by(|a, b| b.1.cmp(&a.1));
        let top: Vec<String> = kinds.iter().take(12).map(|(k, n)| format!("{} {}", k, n)).collect();
        eprintln!(
            "JIT compiled {} refused {} runs {} delegations {} calls {} defs {} dots {} primcalls {} direct {} entries {} apush {} in_place {} compile_ms {:.1} in {:.1} ms; handed back: {}; refused {:?}",
            st.compiled, st.refused, st.runs, st.delegations, st.calls, st.defs_resolved, st.dots, st.primcalls, st.direct, st.entries, st.apush, st.apush_in_place, fumola_jit::mixed_run::COMPILE_US.with(|c| c.get()) as f64 / 1e3, dt.as_secs_f64() * 1e3, top.join(", "), j.refusals.borrow()
        );
    }
}
