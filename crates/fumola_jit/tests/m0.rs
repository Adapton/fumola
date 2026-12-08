//! M0 (^ticket(1004)): numbers, `if`, `let` and recursive functions, compiled and run, each against the interpreter.
use fumola_jit::compile_source;

const PROGRAMS: &[(&str, &str)] = &[
    ("factorial", "func fact(n : Nat) : Nat { if (n == 0) 1 else n * fact(n - 1) }; fact(20)"),
    ("fibonacci", "func fib(n : Nat) : Nat { if (n < 2) n else fib(n - 1) + fib(n - 2) }; fib(24)"),
    ("sum, tail calls", "func sum(n : Nat, acc : Nat) : Nat { if (n == 0) acc else sum(n - 1, acc + n) }; sum(5000, 0)"),
    ("lets", "func f(x : Nat) : Nat { let y = x * 2; let z = y + 3; z * z }; f(7) + f(8)"),
    ("and, or, not", "func g(a : Nat, b : Nat) : Nat { if ((a < b and b < 10) or not (a == 3)) 1 else 0 }; g(3, 5) + g(3, 50) + g(4, 50)"),
];

#[test]
fn m0_compiles() {
    for (name, src) in PROGRAMS {
        let m = compile_source(src).unwrap_or_else(|e| panic!("{}: {}", name, e));
        assert!(m.wat.contains("(export \"main\")"), "{}", name);
    }
}

#[cfg(feature = "run")]
#[test]
fn m0_agrees_and_times() {
    use fumola_semantics::value::Value;
    use std::time::Instant;
    for (name, src) in PROGRAMS {
        let t0 = Instant::now();
        let interp = fumola::eval::eval(src).unwrap_or_else(|e| panic!("{}: interpreter: {:?}", name, e));
        let ti = t0.elapsed();
        let want: i64 = match interp.get() {
            Value::Nat(n) => n.to_string().parse().unwrap(),
            v => panic!("{}: the interpreter answered {:?}", name, v),
        };
        let m = compile_source(src).unwrap();
        let t1 = Instant::now();
        let got = fumola_jit::run::main(&m).unwrap_or_else(|e| panic!("{}: {}\n{}", name, e, m.wat));
        let tc = t1.elapsed();
        println!("M0 {:<16} value {:>12}  interpreter {:>9.3} ms  compiled (with wasmtime's compile) {:>8.3} ms  ratio {:>7.1}",
                 name, got, ti.as_secs_f64() * 1e3, tc.as_secs_f64() * 1e3, ti.as_secs_f64() / tc.as_secs_f64());
        assert_eq!(got, want, "{}", name);
    }
}
