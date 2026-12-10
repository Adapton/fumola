//! M0 and M1 (^ticket(1004)): each program compiled and run, against the interpreter, timed.
use fumola_jit::compile_source;

const PROGRAMS: &[(&str, &str)] = &[
    ("factorial", "func fact(n : Nat) : Nat { if (n == 0) 1 else n * fact(n - 1) }; fact(20)"),
    ("factorial, big", "func fact(n : Nat) : Nat { if (n == 0) 1 else n * fact(n - 1) }; fact(30)"),
    ("fibonacci", "func fib(n : Nat) : Nat { if (n < 2) n else fib(n - 1) + fib(n - 2) }; fib(24)"),
    ("sum, tail calls", "func sum(n : Nat, acc : Nat) : Nat { if (n == 0) acc else sum(n - 1, acc + n) }; sum(5000, 0)"),
    ("lets", "func f(x : Nat) : Nat { let y = x * 2; let z = y + 3; z * z }; f(7) + f(8)"),
    ("and, or, not", "func g(a : Nat, b : Nat) : Nat { if ((a < b and b < 10) or not (a == 3)) 1 else 0 }; g(3, 5) + g(3, 50) + g(4, 50)"),
    ("tuples", "func swap(p : (Nat, Nat)) : (Nat, Nat) { (p.1, p.0) }; let (a, b) = swap((1, 2)); a * 10 + b"),
    // the plain merge sort of ^report(87): arrays, a[i], .size(), prim calls, let (l, r) = ...
    ("merge sort, 2,000", MERGE_SORT),
];

const MERGE_SORT: &str = r#"
func mergeInto(l : [Nat], r : [Nat], i : Nat, j : Nat, acc : [Nat]) : [Nat] {
  if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
  else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
  else if (l[i] <= r[j]) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
  else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
};
func plainSort(a : [Nat]) : [Nat] {
  if (a.size() <= 1) a else {
    let (l, r) = prim "arraySplitAt" (a, a.size() / 2);
    mergeInto(plainSort(l), plainSort(r), 0, 0, [])
  }
};
func build(i : Nat, acc : [Nat]) : [Nat] {
  if (i == 0) acc else build(i - 1, prim "arrayPushBack" (acc, (i * 7919) % 10007))
};
plainSort(build(2000, []))
"#;

#[test]
fn compiles() {
    for (name, src) in PROGRAMS {
        let m = compile_source(src).unwrap_or_else(|e| panic!("{}: {}", name, e));
        assert!(m.wat.contains("(export \"main\")"), "{}", name);
        if name.starts_with("merge sort") {
            assert!(m.wat.contains("(return_call $mergeInto"), "mergeInto's self calls are tail calls");
        }
    }
}

#[cfg(feature = "run")]
#[test]
fn agrees_and_times() {
    use std::time::Instant;
    for (name, src) in PROGRAMS {
        let t0 = Instant::now();
        let want = fumola::eval::eval(src).unwrap_or_else(|e| panic!("{}: interpreter: {:?}", name, e));
        let ti = t0.elapsed();
        let m = compile_source(src).unwrap();
        let t1 = Instant::now();
        let got = fumola_jit::run::main(&m).unwrap_or_else(|e| panic!("{}: {}\n{}", name, e, m.wat));
        let tc = t1.elapsed();
        let shown = format!("{:?}", got);
        println!(
            "JIT {:<18} interpreter {:>10.3} ms  compiled, with wasmtime's own compile {:>9.3} ms  ratio {:>7.1}  value {}",
            name,
            ti.as_secs_f64() * 1e3,
            tc.as_secs_f64() * 1e3,
            ti.as_secs_f64() / tc.as_secs_f64(),
            &shown[..shown.len().min(60)]
        );
        assert_eq!(*got, *want, "{}", name);
    }
}
