use fumola::check::assert_vm_eval as assert_;

#[test]
fn graphical_is_default() {
    assert_(
        "let graphical = switch(@(`adapton(`state))) { case(#Graphical(g)) g }; ()",
        "()",
    )
}

#[test]
fn test_events() {
    assert_(
        r#"
    force (1 := thunk { force (2 := thunk { 44 }) });
    (switch (@(`adapton(`state))) { case (#Graphical(g)) g }).history.events"#,
        r#"
[
  {event = #AddNode(#Symbol(#Nat(1)), #Now, [1]); meta_time = [1]},
  {event = #AddEdge([1001]); meta_time = [1]},
  {event = #AddEdge([1002]); meta_time = [2]},
  {event = #ForceBegin([1002], null); meta_time = [2]},
  {event = #AddNode(#Symbol(#Nat(2)), #Now, [3]); meta_time = [3]},
  {event = #AddEdge([1003]); meta_time = [3]},
  {event = #AddEdge([1004]); meta_time = [4]},
  {event = #ForceBegin([1004], null); meta_time = [4]},
  {event = #ForceEnd([1004]); meta_time = [5]},
  {event = #UpdateEdge([1004]); meta_time = [5]},
  {event = #ForceEnd([1002]); meta_time = [6]},
  {event = #UpdateEdge([1002]); meta_time = [6]}
]"#,
    );
}

/// The same graph, built inside a region.
///
/// Every adapton operation here is handed back to the machine, so this is the
/// direct check that the delegation boundary disturbs nothing: the same twelve
/// events, the same edge ids, the same meta-times. It reads the graph through
/// Fumola itself, so it needs no Rust plumbing to stay true.
#[test]
fn test_events_do_big() {
    assert_(
        r#"
    do big { force (1 := thunk { force (2 := thunk { 44 }) }) };
    (switch (@(`adapton(`state))) { case (#Graphical(g)) g }).history.events"#,
        r#"
[
  {event = #AddNode(#Symbol(#Nat(1)), #Now, [1]); meta_time = [1]},
  {event = #AddEdge([1001]); meta_time = [1]},
  {event = #AddEdge([1002]); meta_time = [2]},
  {event = #ForceBegin([1002], null); meta_time = [2]},
  {event = #AddNode(#Symbol(#Nat(2)), #Now, [3]); meta_time = [3]},
  {event = #AddEdge([1003]); meta_time = [3]},
  {event = #AddEdge([1004]); meta_time = [4]},
  {event = #ForceBegin([1004], null); meta_time = [4]},
  {event = #ForceEnd([1004]); meta_time = [5]},
  {event = #UpdateEdge([1004]); meta_time = [5]},
  {event = #ForceEnd([1002]); meta_time = [6]},
  {event = #UpdateEdge([1002]); meta_time = [6]}
]"#,
    );
}

/// A poke logs `PokeNode` when it makes a version, and nothing when the cell already holds the
/// value; its meta-time ticks either way.
#[test]
fn test_poke_events() {
    assert_(
        r#"
    let _ = prim "adaptonPoke" (prim "adaptonPointer" 7, 1);
    let _ = prim "adaptonPoke" (prim "adaptonPointer" 7, 1);
    let _ = prim "adaptonPoke" (prim "adaptonPointer" 7, 2);
    (switch (@(`adapton(`state))) { case (#Graphical(g)) g }).history.events"#,
        r#"
[
  {event = #PokeNode(#Symbol(#Nat(7)), #Now, [1]); meta_time = [1]},
  {event = #PokeNode(#Symbol(#Nat(7)), #Now, [3]); meta_time = [3]}
]"#,
    );
}

/// A poke of a cell with readers signals them, as a put does, with no allocation edge.
#[test]
fn test_poke_signals() {
    assert_(
        r#"
    let p = 7 := 1;
    let t = 8 := thunk { @(p) };
    let _ = force t;
    let _ = prim "adaptonPoke" (prim "adaptonPointer" 7, 2);
    (switch (@(`adapton(`state))) { case (#Graphical(g)) g }).history.events"#,
        r#"
[
  {event = #AddNode(#Symbol(#Nat(7)), #Now, [1]); meta_time = [1]},
  {event = #AddEdge([1001]); meta_time = [1]},
  {event = #AddNode(#Symbol(#Nat(8)), #Now, [2]); meta_time = [2]},
  {event = #AddEdge([1002]); meta_time = [2]},
  {event = #AddEdge([1003]); meta_time = [3]},
  {event = #ForceBegin([1003], null); meta_time = [3]},
  {event = #AddEdge([1004]); meta_time = [4]},
  {event = #ForceEnd([1003]); meta_time = [5]},
  {event = #UpdateEdge([1003]); meta_time = [5]},
  {event = #PokeNode(#Symbol(#Nat(7)), #Now, [6]); meta_time = [6]},
  {event = #SignalingBegin(#Symbol(#Nat(7)), #Now, [6]); meta_time = [6]},
  {event = #EdgeSignaled([1004]); meta_time = [6]},
  {event = #EdgeSignaled([1003]); meta_time = [6]},
  {event = #SignalingEnd(#Symbol(#Nat(7)), #Now, [6]); meta_time = [6]}
]"#,
    );
}

/// A thunk captures the bindings its body names: made again by the same code where only an unused binding differs
/// (`unused`), it is the same thunk (a matched put: an allocation edge, no new node), and forcing it still finds what its
/// body names. (The same code: a thunk's body carries its source position, so two places never make one thunk.)
#[test]
fn test_thunk_captures_what_it_names() {
    assert_(
        r#"
    let a = 1;
    let mk = func(unused : Nat) : Any { 7 := thunk { a + 1 } };
    let t1 = mk(1);
    let t2 = mk(2);
    let v = force t2;
    (v, (switch (@(`adapton(`state))) { case (#Graphical(g)) g }).history.events.size())"#,
        "(2, 7)",
    );
}

/// A punned record field in a thunk's body reads the variable of its name: the thunk captures it.
#[test]
fn test_thunk_captures_a_punned_field() {
    assert_(
        r#"
    let name = 5;
    let t = 9 := thunk { { name; other = 1 } };
    (force t).name"#,
        "5",
    );
}
