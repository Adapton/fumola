//! M2 (^ticket(1004)): a chunked merge sort on the graph (programs/dcg-sort.fumola), compiled and interpreted: the
//! build from scratch and one removal repaired, each timed inside the program, and the answers checked.
use fumola_jit::compile_source;

fn program(chunks: usize, size: usize, edit: usize) -> String {
    include_str!("../programs/dcg-sort.fumola")
        .replace("CHUNKS", &chunks.to_string())
        .replace("SIZE", &size.to_string())
        .replace("EDIT", &edit.to_string())
}

#[test]
fn m2_compiles() {
    let m = compile_source(&program(64, 32, 17)).unwrap_or_else(|e| panic!("{}", e));
    assert!(m.wat.contains("thunk_0"));
}

#[cfg(feature = "run")]
#[test]
fn m2_agrees_and_times() {
    use fumola_semantics::value::Value;
    let nat = |v: &Value| match v {
        Value::Nat(n) => n.to_string().parse::<u64>().unwrap(),
        Value::Bool(b) => *b as u64,
        other => panic!("{:?}", other),
    };
    let parts = |v: &Value| match v {
        Value::Tuple(vs) => vs.iter().map(|x| nat(&x.get())).collect::<Vec<u64>>(),
        other => panic!("{:?}", other),
    };
    for (chunks, size) in [(64, 32), (256, 32), (64, 128), (512, 16)] {
        let src = program(chunks, size, chunks / 3);
        let want = fumola::eval::eval(&src).unwrap_or_else(|e| panic!("interpreter: {:?}", e));
        let m = compile_source(&src).unwrap();
        let got = fumola_jit::run::main(&m).unwrap_or_else(|e| panic!("{}", e));
        let (w, g) = (parts(&want.get()), parts(&got.get()));
        println!(
            "M2 {:>4} chunks of {:>3}: build {:>9.2} ms interpreted, {:>8.2} compiled ({:>6.1}x); repair {:>8.2} ms interpreted, {:>7.2} compiled ({:>6.1}x)",
            chunks, size, w[3] as f64 / 1e3, g[3] as f64 / 1e3, w[3] as f64 / g[3].max(1) as f64,
            w[4] as f64 / 1e3, g[4] as f64 / 1e3, w[4] as f64 / g[4].max(1) as f64
        );
        assert_eq!(&w[..3], &g[..3], "elements before, after, sorted");
        assert_eq!(g[2], 1, "sorted after the removal");
    }
}

/// M3: the chunk-size continuum at 8,192 elements, from one element a chunk to a single chunk, the build and one
/// removal's repair each timed interpreted and compiled (^report(87)'s question, with compiled code beside it).
#[cfg(feature = "run")]
#[test]
fn m3_continuum() {
    use fumola_semantics::value::Value;
    let parts = |v: &Value| match v {
        Value::Tuple(vs) => vs
            .iter()
            .map(|x| match &*x.get() {
                Value::Nat(n) => n.to_string().parse::<u64>().unwrap(),
                Value::Bool(b) => *b as u64,
                other => panic!("{:?}", other),
            })
            .collect::<Vec<u64>>(),
        other => panic!("{:?}", other),
    };
    let n = 8192;
    for size in [1, 4, 16, 64, 256, 1024, 4096, 8192] {
        let chunks = n / size;
        let src = program(chunks, size, chunks / 3);
        let want = fumola::eval::eval(&src).unwrap_or_else(|e| panic!("interpreter: {:?}", e));
        let m = compile_source(&src).unwrap();
        let got = fumola_jit::run::main(&m).unwrap_or_else(|e| panic!("{}", e));
        let (w, g) = (parts(&want.get()), parts(&got.get()));
        assert_eq!(&w[..3], &g[..3]);
        println!(
            "M3 n={} chunk {:>5} ({:>5} chunks): build {:>9.1} ms interpreted {:>8.1} compiled; repair {:>8.2} ms interpreted {:>7.2} compiled ({:>5.1}x)",
            n, size, chunks, w[3] as f64 / 1e3, g[3] as f64 / 1e3, w[4] as f64 / 1e3, g[4] as f64 / 1e3, w[4] as f64 / g[4].max(1) as f64
        );
    }
}
