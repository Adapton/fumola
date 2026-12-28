//! `fumola eval` without the REPL, so it builds for wasm32-wasip1 too (^ticket(1004): the runtime itself timed as
//! Wasm against native). The bench's command line (`--log-warn eval <program> -i <files...>`), the same imports and
//! prelude, the value printed as `fumola` and `fumola-mixed` print it; nothing compiled, interpreted only.
fn main() {
    // the interpreter recurses deeply on long lists. Native: a thread with a big stack, as fumola-mixed and the
    // tests. WASI has no threads: the stack is the shadow stack the link sets (-zstack-size) and wasmtime's own.
    #[cfg(not(target_os = "wasi"))]
    {
        let t = std::thread::Builder::new().stack_size(2 << 30).spawn(run).expect("a thread");
        if t.join().is_err() {
            std::process::exit(2)
        }
    }
    #[cfg(target_os = "wasi")]
    run()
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
        None => fail("usage: fumola-eval [--stdlib] eval <program> -i <files...>".into()),
    };
    let mut state = fumola::state::State::empty();
    if args.first().is_some_and(|arg| arg == "--stdlib") {
        let modules: &[(&str, &str)] = include!(concat!(env!("OUT_DIR"), "/stdlib.rs"));
        for &(path, src) in modules {
            if let Err(e) = state.set_module(None, path.to_owned(), src) {
                fail(format!("{}: {:?}", path, e))
            }
        }
    }
    for path in files.iter() {
        let src = std::fs::read_to_string(path).unwrap_or_else(|e| fail(format!("{}: {}", path, e)));
        if let Err(e) = state.set_module(None, path.clone(), &src) {
            fail(format!("{}: {:?}", path, e))
        }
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
    match state.eval(&prog) {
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
}

/// A usage or file error: said, and the process exits (no panic, docs/panic-audit.md)
fn fail(msg: String) -> ! {
    eprintln!("fumola-eval: {}", msg);
    std::process::exit(2)
}
