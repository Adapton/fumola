# fumola

Fumola interpreter with Adapton v9 Standing Demand. This crate is part of [Fumola](https://github.com/Adapton/fumola/tree/v0.0.312).
Use nightly Rust. The [language guide](https://fumola.org/) and
[Adapton v9](https://github.com/Adapton/adapton-consensus/blob/v9/standard/release-v9.md)
describe the language and its incremental semantics.

## Release 0.0.312

This release supports [Adapton standard v9](https://github.com/Adapton/adapton-consensus/blob/v9/standard/release-v9.md).
Install the interpreter with nightly Rust. Pass `--stdlib` before `eval` to
load the bundled Fumola modules without a checkout.

```sh
cargo +nightly install fumola --version 0.0.312 --locked
fumola-eval --stdlib eval 'import A "fumola/system/adapton"; let x = `x := 1; let t = `double := thunk { (@ x) * 2 }; let (g, h) = A.Standing.observe(A.Standing.group(), t); x := 4; A.Standing.stabilize(g); A.Standing.value(g, h)'
# ?8
```

## Standing Demand (v9)

Use `A.Standing` in the editor. A group is a value. Pass the latest group to every operation and pair each handle with its own group. Observation forces immediately. Stabilization forces all live registrations in order, including duplicates. Reading a released registration gives `null`. Discard the session if a root fails.

```fumola
let x = `x := 1;
let t = `double := thunk { (@ x) * 2 };
let (g, h) = A.Standing.observe(A.Standing.group(), t);
x := 4;
A.Standing.stabilize(g);
assert (A.Standing.value(g, h) == ?8);
let remaining = A.Standing.release(g, h);
assert (A.Standing.value(remaining, h) == null);
assert ((force t) == 8);
```

Run `python3 tools/check-v9.py ../consensus` with the consensus checkout at v9 and a release build of fumola-eval.
