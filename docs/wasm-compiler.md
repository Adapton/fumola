# Compiling Fumola to Wasm: a design (^ticket(1004))

**The goal.** Run ^report(87)'s sort benchmark with Fumola's code compiled to Wasm instead of stepped by the
small-step interpreter, and measure how much of the gap closes. Today, a removal repaired at 10,000 elements costs
about 160 ms against 8 ms for Rust's own sort of the whole input. The approach follows hazel-jit, which compiles
Hazel to JavaScript: translate the expression forms case by case, keep the parts the compiler does not cover
interpreted, and check every compiled answer against the interpreter's.

It is also a probe for Hazel: Fumola has a demanded computation graph (DCG) and no compiler, and Hazel has a
compiler (hazel-jit) and no DCG. This puts the two together in one language.

## The key decision: thunks stay as they are

The DCG never runs code itself. `AdaptonState::force_begin(pointer)` answers either `CacheHit(time, value)` or
`CacheMiss(body)`, where `body: ThunkBody = Closed<Exp_>` is the thunk's closure (its environment and expression).
The interpreter then evaluates the body and calls `force_end(value)`. A repair goes the same way, through
`repair_step` and `repair_resume`.

So the compiler needs no new kind of thunk:

- **Thunks keep their representation.** They are still `Value::Thunk(Closed<Exp_>)`, and the DCG names, compares
  (structurally, environment included), stores and reuses them exactly as now. Reuse is unchanged by construction.
- **A table maps expressions to compiled functions.** On a cache miss, if the body's expression has a compiled
  function (looked up by the expression's identity), the function runs with the closure's environment; if not, the
  interpreter runs it, as today.
- **Compiled code calls back into the engine for every graph operation:** force, put, cells and `@`, names and
  spaces (`within space`), and peek and poke. Each is an import from the Rust runtime that goes through the same
  `AdaptonState` methods the interpreter uses.

## Values

- **Most values are host values.** A compiled function's values are `externref`s, handles to the runtime's
  `Value_`, for everything but small numbers. Tuples, arrays, variants, options, text and closures are made and
  read through imports. This keeps one representation and makes crossing in and out free; the win comes from
  removing the interpreter's own overhead (the step machine's continuation frames, environment lookups by name,
  pattern matching walked as data), not from unboxing.
- **Numbers get a fast path.** A `Nat` or `Int` that fits in 63 bits is unboxed (an `i64`), with overflow checked.
  On overflow, or on meeting a big number, the operation goes to the runtime's big integers.
- **Variables are Wasm locals.** A function's free variables are read from its closure's environment once, at
  entry, not at every use.

## What gets compiled

Fumola's `Exp` has 60 forms. The benchmark needs about 30:

- **Values and data:** `Var`, `Literal`, `Paren`, `Annot`, `Tuple`, `Proj`, `Opt`, `Variant`, `Array`, `Index`,
  `Dot` (module members).
- **Operators:** `Un`, `Bin`, `Rel`, `Not`, `And`, `Or`.
- **Control:** `If`, `Switch` (patterns compiled to tests and bindings), `Block`, `Do`, `Return`.
- **Functions:** `Function`, `Call`, `Prim`, `DebugShow`.
- **The graph:** `Thunk`, `Force`, `Bang`, `DoAdaptonPutForceThunk`, and the space forms; all of these are calls
  into the runtime.

**Anything else falls back.** A function that uses another form (actors and Candid, async and await, loops and
labels, try and throw, quoted ASTs) is not compiled, and runs interpreted, as hazel-jit's mixed mode does. A
compiled function can call an interpreted one, and the other way round.

## The engine

**Natively,** the runtime embeds wasmtime (Cranelift), behind a cargo feature (`jit`), so the default build and
the browser build are unchanged. **In the browser,** `fumola_wasm` already runs the runtime as Wasm, so compiled
modules could be instantiated beside it later; that is not part of the MVP.

## Checking

- **Every answer agrees with the interpreter.** A program compiled and interpreted gives the same value: a sweep
  over the existing tests and the scripts, as hazel-jit's agreement checks do.
- **The graph agrees with itself.** The repair bench (`tools/chunk-time-sweep.py`) runs with `--jit` and must give
  the same outputs, 0 wrong, and the same counts of evaluations and re-evaluations, since reuse is unchanged.

## Milestones and time budget (estimate 10 to 15 hours; timed)

| Milestone | What it does | Budget |
|---|---|---|
| M0 | The crate skeleton: Exp to WAT for numbers, `if` and calls; wasmtime behind `jit`; a tiny function runs. | 1.5 h |
| M1 | Host values as externrefs, closures, recursion, `switch`, tuples, arrays; the plain merge sort compiled, agreeing, and timed against the interpreter. | 4 h |
| M2 | The graph: cache misses run compiled bodies; force, put, cells, names and spaces as imports; the chunked sort's repairs compiled, 0 wrong. | 4 h |
| M3 | The bench with `--jit`; ^report(87)'s next section: repair time compiled against interpreted, along the chunk continuum. | 2 h |

Builds run on GitHub until the new laptop is set up: wasmtime is a heavy dependency, and a local build crashed the
old laptop.

## Results so far (12-08, GitHub runner)

M0 to M3 run, every answer agreeing with the interpreter. Fibonacci 128× faster compiled, the plain merge sort of
2,000 elements 9×. A chunked merge sort of 8,192 elements on the graph (`programs/dcg-sort.fumola`), across chunk
sizes from 1 to 8,192: a removal repaired 11 to 23× faster, the build 4 to 22× (^report(87), section 4.6). Calls in
tail position are Wasm tail calls (`return_call`).

## M4: mixed mode, so the bench itself compiles

**The gap.** ^report(87)'s bench (`tools/chunk-time-sweep.py`) imports modules (`levelTree`, `List`, `adapton`) and
uses `switch`, options, variants, records, closures and `do within space`, and its thunks are made inside library
code. Today's compiler is standalone: whole programs of top-level functions, with its own copy of the graph in the
host. It cannot run any of that.

**The plan: run compiled code inside the interpreter, as `do big` does.** `vm_big.rs` already evaluates a region on
the Rust stack against the machine's own `Core` and hands any node it does not cover back to the machine in place
(`delegate`, against a watermark), so the graph and every adapton bracket keep one implementation. Mixed mode does the
same with Wasm:

- **The interpreter drives.** The program runs interpreted; the graph is the interpreter's own `AdaptonState`, not a
  copy in the host.
- **Compiled thunk bodies.** In `enter_thunk_body` (`vm_stack_cont.rs`), a body whose expression has a compiled
  function (looked up by the expression's identity) runs as Wasm, and its value goes to `force_end` as an interpreted
  body's would. Repair's `Reevaluate` takes the same path.
- **Imports reach the machine.** The Wasm store holds the `Active` for the call's duration. Graph operations call the
  same `vm_stack_cont` entry points; any expression the compiler does not cover is compiled as a call to an import
  that hands that node to the machine, as `delegate` does, and returns its value.
- **The forms to add,** in the order the bench needs them: `switch` with patterns, options and variants, records and
  `Dot` (module members), calling a closure value (compiled if its body is, delegated if not).

**Checks.** The bench run with and without compiled bodies gives the same outputs and the same counts of evaluations
and re-evaluations (reuse unchanged), then report 87's figures redrawn with a compiled series.

**Budget.** Estimate 4 to 8 hours; the first milestones took about 1.5 hours against 9.5 budgeted.

### Where a compiled repair's time goes (run 48193498501, af5e428)

`FUMOLA_JIT_PROF=1` makes `fumola-mixed` count self time at each boundary: Wasm, each host import, and each kind of hand-over to the machine. The counts are cut at every `prim "clockMicros"` (`vm_jit::set_clock_hook`), so `tools/jit-prof.py` splits each repair on its own. `tools/jit-perf.sh` runs perf on a 100-removal run and groups the samples by crate (`tools/perf-buckets.py`).

Median repair at 10,000 elements, K = 6, profiled: 52.9 ms (40.7 ms unprofiled).

| Where | ms | share |
|---|---|---|
| Host imports | 22.4 | 53% |
| Compiled Wasm | 8.0 | 19% |
| Primitives through the machine | 7.4 | 17% |
| Forms handed back | 4.8 | 11% |

The counting adds about 12 ms, most of it charged to the imports, so the imports' true share is between a quarter and a half.

With one chunk (K = 16), primitives take 28%: the native sort of the whole chunk.

Perf (no counting) gives:

- Wasmtime's host-call wrappers, with the import code inlined into them: about 23%.
- `fumola_semantics::adapton`: about 10% at K = 6, under 1% at K = 16.
- The interpreter: 6–7%.
- Values (Rc drops and clones), im_rc vectors and allocation: about 20%.
- Unresolved addresses: about 35%, most likely the compiled Wasm, since the perf map did not resolve them.
- A HAMT iteration over (MetaTime, Node): about 4%, plus bitmap iteration at about 7%, at K = 6. Something walks the whole node table; worth finding.

The lesson: the cost is the value representation at the boundary, not the graph. Every small Nat that leaves Wasm is boxed as `Rc<Value::Nat(BigUint)>`, every array is an `im_rc::Vector` grown one push at a time, and every import goes through wasmtime's catch_unwind wrapper. Next: keep numbers and arrays in Wasm's representation across a compiled region (as hazel-jit's lists cross as segments), and find that full-table walk.

### Unboxing 1: pushes onto an owned accumulator in place (7c498c7, run 48198104373)

A parameter is *owned* when no other Wasm local can hold its handle. mixed.rs `reads_at` checks that every occurrence only reads it through an import (or is the body's result), or is the array of a `prim "arrayPushBack"` passed in a self-call. A push in a tail self-call then goes to `$h_apush`, which pushes in the slot itself when `Shared::get_mut` finds no other reference. Ownership is off if any non-tail self-call remains. Switch cases and a block's last expression are tail positions now.

The before and after numbers come from different runners, so each speedup is against the interpreter on its own runner:

| Configuration | Repair before | Repair after | Speedup over interpreted | In place |
|---|---|---|---|---|
| 10,000 elements, K = 6 | 36.0 ms | 26.8 ms | 4.0× → 4.8× | 97% |
| 10,000 elements, K = 16 | 34.1 ms | 19.7 ms | 6.5× → 10.8× | 99% |
| 1,000 elements, K = 12 | | | 7.1× → 13.1× | |

The compiled plain sort went from 10× to 16× over interpreted. Counts agree throughout. tests/own.rs checks the emitted code. The profile's shape is unchanged: imports about half, the graph about a tenth.

### Unboxing 2: calls by `entry`, patterns inline (27d3062), and the steps timed in one job (d979f7e, run 48204331890)

A per-import profile (each host import its own category) put `call` at 16% of a K = 6 repair and `match` at 7%.

- **Calls by `entry`.** A compiled closure with plain-variable parameters exports `entry (param i64)`, which takes the call's argument as is. The frame's environment is the closure's own; its name is kept apart (`Frame.me`) and read by `env` on a miss, and by `scoped_env`. The argument gets a slot of its own, one more reference, so the callee never pushes in place onto the caller's array.
- **Inline patterns.** `null`, `?p`, tuples, literals, variables and `_` are tested inline (`isnull`, `isopt`, `unopt`, `proj`).

After the change, `call` is 8% and `match` about 0.

Cross-runner comparisons misled. One runner's interpreter was 1.9× slower than another's while the compiled code was about the same, so the speedup over the interpreter is not a measure across runners. `FUMOLA_JIT_STEPS` (0, 1, 2) switches the changes in one build, and `tools/jit-steps.py` interleaves the variants in one job. Step 0 keeps the cheap import fixes and the tail positions.

Repair medians in ms, from one runner:

| Configuration | Interpreted | Step 0 | Step 1 | Step 2 |
|---|---|---|---|---|
| 1,000 elements, K = 4 | 37.1 | 10.8 | 10.3 | 8.1 |
| 1,000 elements, K = 12 | 24.9 | 2.3 | 1.8 | 1.8 |
| 10,000 elements, K = 6 | 188 | 39.0 | 35.2 | 27.6 |
| 10,000 elements, K = 16 | 306 | 49.0 | 27.5 | 27.7 |

The plain sort at 10,000 elements went from 102 ms at step 0 to 54.6 ms at step 2. Every variant's counts agree with the interpreter's.

Next, with one chunk: `index` (22% of the read-out), `proj`, `apush` and `size`, all crossing as reference-counted values.

### Unboxing 3: a switch on a tuple, without the tuple (81511c8, run 48318131198)

The merge switches on `(xc, yc)` twice per element, and each switch built the pair (`tuple`, a `push` each, `finish`) to take it apart again (a `proj` per case). Now a switch on a tuple literal whose cases are `_` or tuples of inline patterns puts the components in locals and tests them in place (`tuple_switch`). The merge's body went from 7 tuple builds and 16 projections to 5 and 8. The profiler's guard also reads one static flag when profiling is off.

Repair medians in ms, all five variants in one job:

| Configuration | Interpreted | Step 0 | Step 1 | Step 2 | Step 3 |
|---|---|---|---|---|---|
| 1,000 elements, K = 4 | 29.9 | 9.49 | 9.20 | 7.42 | 7.29 |
| 1,000 elements, K = 12 | 19.1 | 2.16 | 1.65 | 1.64 | 1.62 |
| 10,000 elements, K = 6 | 148 | 36.3 | 32.5 | 25.6 | 25.2 |
| 10,000 elements, K = 16 | 238 | 30.9 | 21.0 | 20.6 | 20.5 |

Step 3 is within what three rounds can tell apart for a repair; the build at K = 6 is about 6% faster (497 to 468 ms). Counts agree in every variant.

So removing crossings one kind at a time has reached its limit. The next design avoids conversion: the runtime compiled to Wasm, compiled code linked to it, one representation in one memory, compiled code calling the runtime's functions as plain Wasm calls and reading nothing directly at first. The go/no-go is how much slower the runtime runs as Wasm (`tools/runtime-wasm.py`, `runtime-wasm.yml`).

### One representation: the runtime as Wasm, go/no-go (run 48321321651, a3b7285)

Matthew's design (^ticket(1005)): compile the runtime itself to Wasm and link compiled code to it dynamically (shared memory, table and stack pointer), so values never convert at the boundary; compiled code calls the runtime's functions as plain Wasm calls and reads nothing directly at first.

The go/no-go is how much slower the runtime runs as Wasm. `fumola-eval` (the CLI's eval without the REPL) built native and for wasm32-wasip1, run under the wasmtime CLI 25.0.3, interpreted only, report 87's bench, 3 rounds interleaved in one job (`tools/runtime-wasm.py`, `runtime-wasm.yml`):

| Configuration | Repair, native → Wasm | Plain sort | First run | Wasm ÷ native (repair) |
|---|---|---|---|---|
| 1,000 elements, K = 4 | 47.8 → 75.2 ms | 133 → 217 ms | 425 → 671 ms | 1.57 |
| 1,000 elements, K = 12 | 33.1 → 50.1 ms | 135 → 219 ms | 54 → 83 ms | 1.51 |
| 10,000 elements, K = 6 | 239 → 384 ms | 1,930 → 2,940 ms | 4,075 → 6,505 ms | 1.61 |
| 10,000 elements, K = 16 | 364 → 532 ms | 1,934 → 2,935 ms | 563 → 838 ms | 1.46 |

The runtime as Wasm is 1.46 to 1.63× slower, evenly across repairs, the plain sort and the first run; every count agrees with native. That is near the line drawn beforehand (under about 1.5× pays clearly; 2× or worse narrows it).

What it means for a compiled repair at 10,000 elements, K = 6 (about 25 ms): the runtime's own work (graph, primitives, hand-overs; roughly 40%) would slow by about half, while the host-call share (a quarter to a half) mostly goes. The two roughly cancel, so linking alone is a modest net gain at best; the clear gain needs the next refinement too, compiled code reading the hot values (tuples, array elements, sizes) directly from fixed layouts, so most runtime calls disappear rather than just getting cheaper. With one chunk, where Rust's sort of the chunk is a large share, linking alone may lose.

### The linking probe: Wasm-to-Wasm calls into the runtime against host calls (run 48330227804, 2d059e8)

The other half of the go/no-go: what a crossing costs when the runtime is Wasm and compiled code calls it Wasm to Wasm. The operations compiled code calls most are written once (`fumola_jit/src/probe_core.rs`, mixed_run's encoding: tagged words, a `vals` table, `Rc` values, im_rc vectors) and called three ways from the same loops: from Rust directly; as wasmtime host imports (today); as exports of the runtime compiled to Wasm (`crates/fumola_rt_probe`, wasm32-unknown-unknown). Nanoseconds per element, median of 7 interleaved rounds, one job (`link-probe.yml`):

| n = 10,000 | Rust, direct | host import (today) | linked, Wasm to Wasm | host ÷ linked |
|---|---|---|---|---|
| read: index + proj | 23.0 | 27.1 | 30.9 | 0.88 |
| push: index + apush | 22.9 | 29.9 | 34.3 | 0.87 |
| size | 1.4 | 5.2 | 3.1 | 1.67 |

(n = 1,000: the same shape, 0.87, 0.89 and 1.68.) Every variant computes the same results.

So a wasmtime host call costs only 2 to 4 ns over calling the body from Rust. The time is in the bodies: reference counts, the slot table, the persistent vector, which run 1.3 to 1.8× slower as Wasm. Linking with compiled code reading nothing directly is 11 to 13% slower than today for the operations that matter; it wins only where the body is trivial (size).

What would gain is removing the bodies' work, not the call: compiled code reading fixed layouts itself (a tuple's fields, an array's elements and length) with no reference-count traffic or slot per result, which needs the runtime's values in memory compiled code can read, i.e. the refinement after linking, or Wasm-side representations for the hot values.

### Direct reads of a fixed layout (run 48346254783)

The third probe: arrays and tuples in a fixed layout in the runtime's memory (`probe_flat.rs`: array `[rc, len, cap, data]`, tuple `[rc, len, fields...]`, the same tagged words), read by compiled loops with plain loads: a bounds check, an element, its field; a push that adds one to the element's count and stores, calling the runtime only to grow; a size that is one load. Nanoseconds per element, n = 10,000, median of 7 interleaved rounds; every variant computes the same results:

| loop | Rust, direct (today's bodies) | host import (today) | Wasm to Wasm | direct reads | Rust, same layout |
|---|---|---|---|---|---|
| read: index + proj | 21.6 | 31.9 | 44.8 | 2.12 | 0.55 |
| push: index + apush | 27.1 | 37.4 | 49.8 | 6.24 | 2.35 |
| size | 1.6 | 6.6 | 7.0 | 2.09 | 0.27 |

Direct reads are 15x faster than today's host calls for an element and its field, 6x for a push, 3x for a size. (This run's Wasm-to-Wasm calls were 25-35% slower than host calls, against 11-13% in the first probe: runner variance; the conclusion is the same.) The probe leaves out what the real design must add: the runtime's own operations using the same layout (or converting at a compiled region's edges), and freeing.

### The monolithic Wasm MVP (run 48358258550, 7b48751)

Fumola's runtime compiled to Wasm (`crates/fumola_mono`, wasm32-wasip1, its 28 operations exported from `mixed_core.rs`) with the compiler's front half installed: on a body's second run it generates the body's text and finds the precompiled function by `mixed::wat_hash`. `tools/mono-record.sh` records the bodies today's compiler makes; `tools/mono-link.py` renames their imports to the runtime's exports, adds a dispatcher (`jit_run`, a br_table), and links everything with Binaryen's `wasm-merge` into one module (6.2 MB), then `wasm-opt -O3` (5.2 MB). `tools/mono-bench.py` times it in one job against today's compiler; 51 bodies, every lookup found, every count agrees.

| ms | today | monolith | + wasm-opt | runtime as Wasm, interpreting |
|---|---|---|---|---|
| 10,000, K = 6, repair | 32.7 | 40.2 | 37.3 | 372 |
| 10,000, K = 14, repair | 24.9 | 31.2 | 28.5 | 518 |
| 10,000, plain sort | 61.3 | 66.4 | 54.4 | 2,755 |
| 500, K = 9, repair | 1.13 | 1.54 | 1.43 | 23.2 |
| 500, K = 9, first run | 19.0 | 6.8 | 6.2 | 39.0 |

Repairs are 0.78-0.88x today's speed after wasm-opt: the runtime's work, now Wasm, is ~1.5x slower, and repairs are mostly that work. The plain sort, mostly crossings, gains (1.13x at 10,000). Small first runs gain from compiling ahead of time. Next rung: fixed layouts, so the calls the monolith now makes directly become loads.

### The monolith at every size, with the output tree (run 48364577247, 775413e)

The output is now a level tree over the sorted chunk stream (`levelTree.chunkStreamTree`, Matthew's design): a repair ends when its root is forced again, so demand is incremental too. With it, at K = 10 a repair grows 2.3x from 20,000 to 100,000 elements (58 -> 136 ms today, 45 -> 106 ms in the optimized monolith) while the plain sort grows 5.3x. The monolith after wasm-opt: slower than today at 500 and 1,000 elements (0.78-0.81x), faster from 10,000 up at the soonest-payoff levels (1.05-1.18x) and from 30,000 up at the fastest-repair levels (1.17-1.29x); the plain sort faster everywhere (1.2-2.6x).

### Rung 3, planned: direct handles, then fixed layouts

1. **Direct handles (in the monolith; the native path unchanged).** Today a non-small value crosses as a slot index (word = slot << 1) into `MHost.vals`, and every result of `index`, `proj`, `unopt`, `field` takes a new slot (an Rc clone, a Vec push, a drop at the run's end). Instead, results borrowed from a container that outlives the compiled run cross as a tagged pointer to the runtime's own value: words become slot << 2 for slots, (ptr << 2) | 2 for borrowed pointers (true stays 2, false a fixed slot word), and `dec` of a pointer word clones the Rc (`Shared::from_ptr`, to add to fumola_syntax shared.rs). A borrowed element stays alive because its container does (containers are never mutated except by an owned in-place push, which keeps existing elements). Expected: the slot push and the reference-count traffic gone from every read; the persistent vector's lookup stays.
2. **Fixed layouts.** Arrays (chunks are small) as a flat, reference-counted buffer {rc, len, cap, elements} with copy on write, tuples as {rc, len, fields}, so the monolith's compiled code reads them with loads (the probe: 2 ns for an element and its field, against 32). This changes the runtime's Value::Array representation (today an im_rc Vector), so it needs Matthew's go-ahead after step 1 is measured.
