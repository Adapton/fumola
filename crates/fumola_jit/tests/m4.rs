//! M4 (^ticket(1004)): mixed mode, compiled bodies inside the interpreter. Each program runs interpreted and with
//! the compiler installed, and must give the same value; the compiler's counts show it compiled something.
#![cfg(feature = "run")]

const PROGRAMS: &[(&str, &str)] = &[
    ("fibonacci", "func fib(n : Nat) : Nat { if (n < 2) n else fib(n - 1) + fib(n - 2) }; fib(20)"),
    ("closures", "func adder(k : Nat) : Nat -> Nat { func (x : Nat) : Nat { x + k } }; let a = adder(3); func go(i : Nat, acc : Nat) : Nat { if (i == 0) acc else go(i - 1, a(acc)) }; go(200, 0)"),
    ("switch on options", "func f(o : ?Nat) : Nat { switch o { case (?n) n * 2; case null 7 } }; func go(i : Nat, acc : Nat) : Nat { if (i == 0) acc else go(i - 1, acc + f(if (i % 2 == 0) ?i else null)) }; go(100, 0)"),
    ("switch on variants", "func f(v : {#a : Nat; #b}) : Nat { switch v { case (#a n) n; case (#b) 1 } }; func go(i : Nat, acc : Nat) : Nat { if (i == 0) acc else go(i - 1, acc + f(if (i % 3 == 0) #a(i) else #b)) }; go(90, 0)"),
    ("text, handed back", "func f(i : Nat) : Text { if (i == 0) \"\" else \"x\" # f(i - 1) }; f(30)"),
    ("let patterns", "func f(p : (Nat, ?Nat)) : Nat { let (a, ?b) = p; a + b }; func go(i : Nat, acc : Nat) : Nat { if (i == 0) acc else go(i - 1, acc + f((i, ?1))) }; go(50, 0)"),
    // (^ticket(1007): mergeSort's example pairs stopped in compiled code at float arithmetic) floats through
    // compiled arithmetic and comparisons, which now take the interpreter's own operations for anything but whole numbers
    // (the interpreter orders neither floats nor text: vm_ops says so, so neither does this test)
    ("floats", "func f(x : Float, i : Nat) : Float { if (i == 0) x else f(x * 1.5 - (x / 2.0) + 0.25, i - 1) }; func g(i : Nat, acc : Float) : Float { if (i == 0) acc else g(i - 1, acc + f(1.0, 3) / 4.0) }; g(40, 0.0)"),
    ("merge sort", r#"
func mergeInto(l : [Nat], r : [Nat], i : Nat, j : Nat, acc : [Nat]) : [Nat] {
  if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
  else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
  else if (l[i] <= r[j]) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
  else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
};
func plainSort(a : [Nat]) : [Nat] {
  if (a.size() <= 1) a else { let (l, r) = prim "arraySplitAt" (a, a.size() / 2); mergeInto(plainSort(l), plainSort(r), 0, 0, []) }
};
func build(i : Nat, acc : [Nat]) : [Nat] { if (i == 0) acc else build(i - 1, prim "arrayPushBack" (acc, (i * 7919) % 10007)) };
plainSort(build(2000, []))
"#),
];

#[test]
fn m4_agrees() {
    use std::time::Instant;
    for (name, src) in PROGRAMS {
        let t0 = Instant::now();
        let want = fumola::eval::eval(src).unwrap_or_else(|e| panic!("{}: interpreter: {:?}", name, e));
        let ti = t0.elapsed();
        let t1 = Instant::now();
        let (got, stats, refused) = fumola_jit::mixed_run::eval_mixed(src).unwrap_or_else(|e| panic!("{}: mixed: {}", name, e));
        let tm = t1.elapsed();
        println!(
            "M4 {:<20} interpreted {:>9.2} ms, mixed {:>9.2} ms ({:>5.1}x); {:?}; refused {:?}",
            name,
            ti.as_secs_f64() * 1e3,
            tm.as_secs_f64() * 1e3,
            ti.as_secs_f64() / tm.as_secs_f64(),
            stats,
            refused
        );
        assert_eq!(*got, *want, "{}", name);
        assert!(stats.compiled > 0, "{}: nothing compiled", name);
    }
}

/// The M2 program (a chunked sort on the graph), now with the interpreter driving: thunk bodies run compiled.
#[test]
fn m4_graph_agrees() {
    let src = include_str!("../programs/dcg-sort.fumola").replace("CHUNKS", "64").replace("SIZE", "32").replace("EDIT", "21");
    let want = fumola::eval::eval(&src).unwrap();
    let (got, stats, refused) = fumola_jit::mixed_run::eval_mixed(&src).unwrap_or_else(|e| panic!("{}", e));
    let parts = |v: &fumola_semantics::value::Value| format!("{:?}", v);
    println!("M4 dcg-sort: interpreted {} / mixed {}; {:?}; refused {:?}", parts(&want), parts(&got), stats, refused);
    match (&*want, &*got) {
        (fumola_semantics::value::Value::Tuple(w), fumola_semantics::value::Value::Tuple(g)) => {
            assert_eq!(w.iter().take(3).collect::<Vec<_>>(), g.iter().take(3).collect::<Vec<_>>())
        }
        _ => panic!("not tuples"),
    }
    assert!(stats.compiled > 0);
}
