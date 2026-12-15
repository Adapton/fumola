//! Timed spans (`prim "adaptonTimeBegin"` and `"adaptonTimeEnd"`, adapton.fumola's `timeBegin`, `timeEnd` and `timed`):
//! a span's begin and end are history events at their place, taking no meta-time, and the end carries what the engine
//! counted within the span: puts, gets, the program's own forces, misses, re-evaluations and reuses (the consensus
//! standard's version 3, Adapton/adapton-consensus#9; adapton-ml's `Engine.time_begin` and `time_end`).
use fumola::check::assert_vm_eval as assert_;

/// A miss then a hit in one span; a change and a repair that re-evaluates in the next.
#[test]
fn each_span_end_carries_its_counts() {
    assert_(
        "let _ = prim \"adaptonTimeBegin\" \"a\";
         let c = `c := 1; let t = `t := thunk { let v = @(c); v + 1 }; let x = force t; let y = force t;
         let _ = prim \"adaptonTimeEnd\" \"a\";
         let _ = prim \"adaptonTimeBegin\" \"b\";
         c := 5; let z = force t;
         let _ = prim \"adaptonTimeEnd\" \"b\";
         let h = prim \"adaptonPeekHistory\" ();
         var spans = [];
         for (e in h.events.vals()) {
           switch (e.event) { case (#timeEnd(l, n)) { spans := prim \"arrayPushBack\" (spans, (l, n)) }; case _ {} }
         };
         (x, y, z, h.events[0], spans)",
        "(2, 2, 6, { metaTime = 0; event = #timeBegin(\"a\") },
          [(\"a\", [2, 1, 2, 1, 0, 1]), (\"b\", [1, 1, 1, 0, 1, 0])])",
    )
}

/// A span ends only as the innermost open one.
#[test]
fn a_span_ends_innermost_first() {
    match fumola::eval::eval(
        "let _ = prim \"adaptonTimeBegin\" \"a\"; let _ = prim \"adaptonTimeBegin\" \"b\"; prim \"adaptonTimeEnd\" \"a\"",
    ) {
        Err(fumola::Error::Interruption(_)) => {}
        r => panic!("expected an interruption, not {:?}", r),
    }
}
