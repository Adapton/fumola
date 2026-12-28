# `fumola`

Fumola is an experimental programming language. Its surface is conventional and
borrowed from Motoko — functions, records, variants, modules — and its execution
model is **Adapton**: a program's run leaves behind a demanded computation graph
of what it named, read and demanded, and that graph is what a later run reuses.

**[fumola.org](https://fumola.org)** — what the
primitives are, where they come from, the papers, the project's history, and a
Fumola console you can run in the browser.

This file is the practical half: how to build it, run it, test it, and change it.

---

## Release 0.0.312

This release supports [Adapton standard v9](https://github.com/Adapton/adapton-consensus/blob/v9/standard/release-v9.md).
Install the interpreter with nightly Rust. Pass `--stdlib` before `eval` to
load the bundled Fumola modules without a checkout.

```sh
cargo +nightly install fumola --version 0.0.312 --locked
fumola-eval --stdlib eval 'import A "fumola/system/adapton"; let x = `x := 1; let t = `double := thunk { (@ x) * 2 }; let (g, h) = A.Standing.observe(A.Standing.group(), t); x := 4; A.Standing.stabilize(g); A.Standing.value(g, h)'
# ?8
```

## Quick start

Fumola needs a **nightly** toolchain: `fumola_syntax` uses
`#![feature(negative_impls)]`, which stable rejects.

```bash
rustup toolchain install nightly && rustup default nightly
cargo build
```

The first build takes a few minutes — `lalrpop` parser generation dominates — so
keep the cargo cache warm rather than running `cargo clean`.

Then evaluate something:

```bash
cargo run -- eval "1 + 2"
# 3

cargo run -- eval 'force(`t := thunk { 6 * 7 })'
# 42
```

Or start a REPL with the whole Fumola library already imported:

```bash
./fumola-repl.sh
```

## The CLI

```
fumola [OPTIONS] <COMMAND>

Commands:  check  echo  format  eval  repl  test
Options:   -i, --import <FILE>...   Import one or more module files
           --log-trace / --log-debug / --log-warn
```

`--import` is how the library gets in scope. The helper scripts all pass every
`.fumola` file under `fumola/`:

```bash
cargo run -- eval 'import G "fumola/examples/gcd"; G.gcd(12, 18)' \
  --import $(find -L fumola -name "*.fumola" | sort)
# 6
```

> **Note.** `get`, `peek` and `pointer` are *not* CLI builtins. They are prelude
> helpers that the `fumola_wasm` crate defines for its JavaScript hosts, over
> `@` and `prim "adaptonPointer"`. In the CLI, `:=`, `thunk` and `force` work
> directly; the browser console on the site above is the easiest place to try
> the full set.

## Crossover plots

How many edits pay for building the demanded computation graph? These
[Hazel report 92](https://matthewhammer.org/hazel/reports/092/#figure-2)
plots compare compiled Fumola’s incremental merge sort with a fresh array
sort after every removal. The dashed orange line is the fresh sort. Each
blue line includes the initial build and subsequent repairs at one demand.
Darker lines request more output. K controls chunking.

| 50,000 values · K = 8 | 50,000 values · K = 12 |
|---|---|
| ![50,000 values at K 8](docs/report92/figure-2.svg) | ![50,000 values at K 12](docs/report92/figure-3.svg) |
| **100,000 values · K = 8** | **100,000 values · K = 12** |
| ![100,000 values at K 8](docs/report92/figure-6.svg) | ![100,000 values at K 12](docs/report92/figure-7.svg) |

At [100,000 values and K = 12](https://matthewhammer.org/hazel/reports/092/#figure-7),
the estimated crossover was **0.73 edits** for the first chunk and **2.71 edits**
for full demand. Fractional counts are intersections of timing lines.
Only full demand asks both sides for the complete sorted output.

These are report 92’s December 12, 2026 measurements, medians of three rounds
from runs [49037427587](https://github.com/Adapton/fumola/actions/runs/49037427587)
and [49037429860](https://github.com/Adapton/fumola/actions/runs/49037429860).
Figures 2, 3, 6 and 7 are reproduced here as standalone SVGs.

## Tests

Exactly what CI runs, in order:

```bash
cargo build
cargo test            # Rust unit tests
./fumola-test.sh      # Fumola unit tests (runs `fumola test` over the library)
./fumola-scripts.sh   # the example scripts in scripts/, each must exit 0
```

To see log output from a failing Rust test:

```bash
RUST_LOG=trace cargo test -- --nocapture
```

`cargo test` also covers the JavaScript boundary — `crates/fumola_wasm/tests/`
has `test_instances.rs`, `test_structures.rs` and `test_symbols.rs`.

## Using Fumola from JavaScript

The runtime is published as a wasm module on every push to `main`:

```js
import init, { fumola_create, fumola_eval_top }
  from "https://fumola.org/fumola_wasm.js";

await init();
const id = fumola_create();
fumola_eval_top(id, "`x := 41; get(`x) + 1");
// {"ok":true,"tag":"Int","value":"42"}
```

An instance is a persistent Adapton store: re-evaluating against the same `id`
reuses what the last run built. `fumola_eval` wraps your program as
``force(`name := thunk { ... })``, which is what makes an edit incremental;
`fumola_eval_top` runs it at the top level instead. `fumola_ensure_mode(id, m)`
picks the semantics — `"graphical"` keeps the DCG, `"simple"` does not.

Values can come in as values rather than as source text.
`fumola_define_json(id, name, json)` binds `name` at the top level to a JSON
value, and `fumola_eval_top_with(id, text, bindings)` binds each field of a
JSON object the same way and then evaluates `text`, so a call's arguments
cross whatever their size and its text stays a few characters:

```js
fumola_eval_top_with(id, "find_at(cells, 0, cells.size(), c, r)",
  JSON.stringify({ cells, c: 2, r: 3 }));
```

A number reads as a `Nat` (a whole number from 0 up), an `Int` (a whole
number below 0) or a `Float`; text, booleans and `null` as themselves; an
array as an array; an object as a record, except that one whose keys are
`tag` and, optionally, `value` is a variant (`{"tag": "Way", "value": "E"}` is
`#Way("E")`). The bindings of a program that fails are dropped with it.

To build the pair yourself:

```bash
rustup target add wasm32-unknown-unknown
cargo build --release --target wasm32-unknown-unknown -p fumola_wasm --no-default-features
wasm-bindgen --target web --out-dir site \
  target/wasm32-unknown-unknown/release/fumola_wasm.wasm
```

`--no-default-features` drops the `repl` feature, whose `rustyline` dependency
does not build for wasm32. The `wasm-bindgen` CLI must match the `wasm-bindgen`
crate version exactly, or the bindings will not load.

## With Hazel

[Hazel](https://hazel.org) embeds Fumola through **livelits** — graphical
literals in the program text that expand to the expression they stand for. The
integration is experimental and lives on a branch:

- [`hazelgrove/hazel@fumola-livelit-mvp`](https://github.com/hazelgrove/hazel/tree/fumola-livelit-mvp) — the source
- **[a live build](https://hazel.org/build/fumola-livelit-mvp/)** — nothing to install; open the Fumola chapters from the documentation cards
- [`docs/livelits.md`](https://github.com/hazelgrove/hazel/blob/fumola-livelit-mvp/docs/livelits.md) — the four livelits and what crosses the boundary

Hazel loads the published wasm by default. To point it at your own build,
from a Hazel checkout:

```bash
FUMOLA_REPO=/path/to/fumola ./scripts/build-fumola-wasm.sh
```

## Repository layout

| | |
| --- | --- |
| `crates/fumola` | the CLI and the library entry point |
| `crates/fumola_syntax` | AST and lexer |
| `crates/fumola_parser` | the `lalrpop` grammar |
| `crates/fumola_semantics` | the VM, and `adapton/` — `simple.rs` and `graphical/`, behind one `AdaptonState` trait |
| `crates/fumola_wasm` | the JavaScript boundary: instance store, value translation |
| `crates/fumola_proc_macro` | compile-time Fumola expressions in Rust |
| `fumola/` | the Fumola library: `collections/`, `examples/`, `system/adapton` |
| `scripts/` | runnable examples, each exercised by CI |
| `replayground-www/` | the DCG viewer: `python3 build.py` then `python3 -m http.server` |
| `vscode/` | syntax, grammar and the Fumola Dark theme |
| `pages/index.html` | the source of the site above |

## Contributing

Contributions are welcome. A few things worth knowing before a PR:

- **Nightly**, as above. There is no `rust-toolchain` file; CI installs nightly explicitly.
- **`Cargo.lock` is gitignored**, so dependency versions resolve fresh. If a build breaks for you and not for CI, that is the first place to look.
- **CI runs the four commands** under [Tests](#tests) on every PR — `cargo build`, `cargo test`, `./fumola-test.sh`, `./fumola-scripts.sh`. Running them locally first is the whole checklist.
- **A new example script** in `scripts/` becomes part of CI automatically, since `fumola-scripts.sh` globs the directory. It must exit 0.

See the [contributor guidelines](.github/CONTRIBUTING.md) for the rest.

## Consensus

The graphical interpreter implements the [v8 history format](https://github.com/Adapton/adapton-consensus/blob/v8/standard/release-v8.md). With `import A "fumola/system/adapton"`, use `A.countVector()` for a snapshot and `A.resetStats()` between measurement windows. Default history mode keeps the graph log. Set `FUMOLA_PERF=1` for timing alone, or add `FUMOLA_COUNTS=1` for counters without history.

In history mode, call `A.checkpoint(root)` after an outer force. Unwrap the optional observation and append it to an array in demand order. Export with `A.IntoJSON.fromHistory(A.peekHistory(), checkpoints)`. Each output root has an independent baseline. The [agreement driver](tools/check-v8.py) runs QuickHull and mergeSort with and without capture.

Build `cargo +nightly build --release -p fumola --bin fumola-eval`, then run `python3 tools/check-v8.py ../adapton-consensus` for the new checks and `python3 tools/check-v6.py ../adapton-consensus out` for the inherited fixtures.

CI uses [`consensus-ref`](consensus-ref) to select the [adapton-consensus](https://github.com/Adapton/adapton-consensus) checkout.
Run the shared experiments with that checkout to reproduce the check. The checker compares
outputs with fresh computations and normalized DCG histories with the standard.
Timing and crossover points are measured separately.

This port is a **Secondary** member. Once the Core implementations agree on a change,
Secondary ports can advance independently by updating their reference and rerunning the checks.
See the [adoption process](https://github.com/Adapton/adapton-consensus/blob/main/WORKFLOW.md) and [member status](https://github.com/Adapton/adapton-consensus/blob/main/members.json).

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
