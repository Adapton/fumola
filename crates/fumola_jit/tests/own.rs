//! ^ticket(1004), unboxing: which accumulators the compiler pushes onto in place (`$h_apush`), checked on the code it
//! emits; no wasmtime needed. (Whether the pushes agree with the interpreter is m4.rs's, on GitHub.)
use fumola_jit::mixed::compile_body;
use fumola_syntax::ast::{Dec, Function};

fn funcs(src: &str) -> Vec<Function> {
    let prog = fumola::check::parse(src).unwrap();
    prog.vec.iter().filter_map(|d| if let Dec::Func(f) = &d.0 { Some(f.clone()) } else { None }).collect()
}

fn wat(src: &str, name: &str) -> String {
    let f = funcs(src).into_iter().find(|f| f.name.as_ref().map(|n| n.0.id().string.as_str() == name).unwrap_or(false)).expect(name);
    compile_body(&f.exp, Some(&f)).map(|b| b.wat).unwrap()
}

const MERGE: &str = r#"
func mergeInto(l : [Nat], r : [Nat], i : Nat, j : Nat, acc : [Nat]) : [Nat] {
  if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
  else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
  else if (l[i] <= r[j]) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
  else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
};
"#;

#[test]
fn merge_pushes_in_place() {
    let w = wat(MERGE, "mergeInto");
    assert_eq!(w.matches("$h_apush (local.get 4)").count(), 2, "{}", w);
    assert!(!w.contains("(call $body "), "{}", w);
}

#[test]
fn switch_cases_are_tail_positions() {
    let src = r#"
func walk(xs : ?(Nat, Nat), acc : [Nat]) : [Nat] {
  switch xs {
    case null acc;
    case (?(a, b)) { let c = a + b; walk(null, prim "arrayPushBack" (acc, c)) };
  }
};
"#;
    let w = wat(src, "walk");
    assert!(w.contains("(return_call $body"), "{}", w);
    assert!(w.contains("(call $h_apush"), "{}", w);
}

#[test]
fn an_alias_keeps_the_copy() {
    // `b` names the same array: an in-place push would change what `b` reads
    let src = r#"
func f(i : Nat, acc : [Nat]) : Nat {
  let b = acc;
  if (i == 0) b.size() else f(i - 1, prim "arrayPushBack" (acc, i))
};
"#;
    let w = wat(src, "f");
    assert!(!w.contains("(call $h_apush"), "{}", w);
}

#[test]
fn a_later_argument_naming_it_keeps_the_copy() {
    let src = r#"
func f(i : Nat, acc : [Nat], n : Nat) : Nat {
  if (i == 0) n else f(i - 1, prim "arrayPushBack" (acc, i), acc.size())
};
"#;
    let w = wat(src, "f");
    assert!(!w.contains("(call $h_apush"), "{}", w);
}

#[test]
fn a_non_tail_self_call_keeps_the_copy() {
    let src = r#"
func f(i : Nat, acc : [Nat]) : [Nat] {
  if (i == 0) acc else { let r = f(i - 1, prim "arrayPushBack" (acc, i)); r }
};
"#;
    let w = wat(src, "f");
    assert!(!w.contains("(call $h_apush"), "{}", w);
}

#[test]
fn a_returned_alias_in_a_let_keeps_the_copy() {
    // `acc` as a let's value is a raw copy, even though `acc` as the result would not be
    let src = r#"
func f(i : Nat, acc : [Nat]) : Nat {
  let b = if (i == 0) acc else acc;
  if (i == 0) b.size() else f(i - 1, prim "arrayPushBack" (acc, i))
};
"#;
    let w = wat(src, "f");
    assert!(!w.contains("(call $h_apush"), "{}", w);
}

/// A function's source cut out of a library module, from `func <name>` to its closing line `  };`.
fn cut(path: &str, name: &str) -> String {
    let src = std::fs::read_to_string(format!("{}/../../{}", env!("CARGO_MANIFEST_DIR"), path)).unwrap();
    let start = src.find(&format!("func {}", name)).expect(name);
    let end = start + src[start..].find("\n  };").expect("its end") + 5;
    src[start..end].to_string()
}

#[test]
fn the_benchs_chunk_merge_pushes_in_place() {
    let src = cut("fumola/collections/levelTree.fumola", "chunkMerge<X>");
    let w = wat(&src, "chunkMerge");
    assert_eq!(w.matches("(call $h_apush").count(), 2, "{}", w);
    assert!(!w.contains("(call $body "), "{}", w);
}

#[test]
fn the_merges_patterns_are_inline_and_it_has_an_entry() {
    let src = cut("fumola/collections/levelTree.fumola", "chunkMerge<X>");
    let w = wat(&src, "chunkMerge");
    assert!(!w.contains("(call $h_match"), "{}", w);
    assert!(w.contains("(call $h_isopt") && w.contains("(call $h_isnull"), "{}", w);
    assert!(w.contains("(export \"entry\")"), "{}", w);
    assert_eq!(w.matches('(').count(), w.matches(')').count(), "balanced");
}

// Step 3: a switch on a tuple literal tests its components where they are, never building the tuple.
const PAIR: &str = r#"
func f(a : ?Nat, b : ?Nat) : Nat {
  switch (a, b) {
    case (null, null) 0;
    case (?x, null) x;
    case (null, ?y) y;
    case (?x, ?y) x + y;
  }
};
"#;

#[test]
fn a_switch_on_a_pair_builds_no_tuple() {
    let w = wat(PAIR, "f");
    // the body alone: `entry` takes the call's argument apart with `proj`, as every entry does
    let body = &w[w.find("(func $body").unwrap()..w.find("(func (export \"run\")").unwrap()];
    assert!(!body.contains("(call $h_tuple"), "{}", w);
    assert!(!body.contains("(call $h_match"), "{}", w);
    assert!(!body.contains("(call $h_proj"), "{}", w);
    assert_eq!(w.matches('(').count(), w.matches(')').count(), "balanced");
}

#[test]
fn a_case_naming_the_whole_pair_builds_it() {
    let src = r#"
func f(a : ?Nat, b : ?Nat) : Nat {
  switch (a, b) {
    case (null, _) 0;
    case p 1;
  }
};
"#;
    let w = wat(src, "f");
    assert!(w.contains("(call $h_tuple"), "{}", w);
}

#[test]
fn the_benchs_chunk_merge_builds_no_pair_to_switch_on() {
    let src = cut("fumola/collections/levelTree.fumola", "chunkMerge<X>");
    let w = wat(&src, "chunkMerge");
    // both `switch (xc, yc)`: neither builds the pair. Step 2 built 7 tuples and took 16 projections; the 5 left are
    // call arguments, and the 8 projections take apart what calls return
    let body = &w[w.find("(func $body").unwrap()..w.find("(func (export \"run\")").unwrap()];
    assert_eq!(body.matches("(call $h_tuple").count(), 5, "{}", w);
    assert_eq!(body.matches("(call $h_proj").count(), 8, "{}", w);
    assert_eq!(w.matches('(').count(), w.matches(')').count(), "balanced");
}
