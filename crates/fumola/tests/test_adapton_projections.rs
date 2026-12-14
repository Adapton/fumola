//! Projected gets (`prim "adaptonGetAt"`, adapton.fumola's `getAt`): an edge that depends on part of a cell's
//! contents, as adapton-ml's `get_at` (Adapton/adapton-ml#3). Signaling applies the edge's projection to the new
//! contents and marks the edge only if that part changed; a repair compares the projected parts. The counts are the
//! reserved symbols under `` `adapton(`counts) ``. (adapton-ml's test/test_adapton.ml, "projections".)
use fumola::check::assert_vm_eval as assert_;

/// A change to another component signals nothing through the edge; a change to its own re-runs the reader.
#[test]
fn a_projected_get_ignores_a_change_to_another_component() {
    assert_(
        "let c = `p := (1, 2); let t = `px := thunk { 10 * prim \"adaptonGetAt\" (c, [#field(0)]) };
         let a = force t; c := (1, 99); let b = force t; let r1 = @(`adapton(`counts)(`reevaluations));
         c := (3, 99); let d = force t;
         (a, b, r1, d, @(`adapton(`counts)(`reevaluations)))",
        "(10, 10, 0, 30, 1)",
    )
}

/// By index in an array, by key in an array of pairs (an option), and several at once (a tuple of parts); and a
/// variant's arguments by position. (Keys are texts: two occurrences of a quoted `` `b `` are different values.)
#[test]
fn projections_by_index_by_key_by_pick_and_through_a_variant() {
    assert_(
        "let a = `a := [\"p\", \"q\", \"r\"]; let ta = `elem := thunk { prim \"adaptonGetAt\" (a, [#index(2)]) };
         let l = `l := [(\"a\", 1), (\"b\", 2)]; let tl = `lookup := thunk { prim \"adaptonGetAt\" (l, [#key(\"b\")]) };
         let n = `n := (1, (2, 3), 4);
         let tn = `both := thunk { prim \"adaptonGetAt\" (n, [#pick([[#field(0)], [#field(1), #field(0)]])]) };
         let v = `v := #branch(5, 10, 11); let tv = `child := thunk { prim \"adaptonGetAt\" (v, [#field(2)]) };
         let first = (force ta, force tl, force tn, force tv);
         a := [\"x\", \"y\", \"r\"]; l := [(\"a\", 7), (\"b\", 2)]; n := (1, (2, 9), 8); v := #branch(6, 12, 11);
         let same = (force ta, force tl, force tn, force tv);
         let r1 = @(`adapton(`counts)(`reevaluations));
         l := [(\"a\", 7)];
         let gone = force tl;
         (first == same, r1, gone, @(`adapton(`counts)(`reevaluations)))",
        "(true, 0, null, 1)",
    )
}

/// A value without the part a projection takes is a type mismatch at the get.
#[test]
fn a_projection_past_the_end_fails() {
    match fumola::eval::eval("let c = `c := (1, 2); prim \"adaptonGetAt\" (c, [#field(5)])") {
        Err(fumola::Error::Interruption(_)) => {}
        r => panic!("expected an interruption, not {:?}", r),
    }
}
