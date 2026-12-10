#!/usr/bin/env python3
# ^ticket(1007): an edit to the caller, then the same program again, in one process, two ways, both on Fumola's runtime
# compiled to Wasm and run by node (tools/mono-dyn.mjs), rounds interleaved:
#   interp  the browser hybrid, as Fumola runs in a page today: the runtime interpreting everything (FUMOLA_JIT=0)
#   dyn     bodies compiled and linked to the runtime while the program runs; after the edit only the changed bodies
#           are compiled again, the rest found by their text (FUMOLA_JIT=1 FUMOLA_MONO_DYN=1)
# The program runs one of mergeSort.fumola's examples; the edit (Matthew, 2026-12-10: change the caller, not levelTree;
# only the input size, by one, or the edit's position) changes one constant in that example; the second run keeps the
# first run's DCG. Each run prints the example's time in microseconds; the stderr MONO lines say what was linked.
#   ROUNDS=3 python3 tools/dyn-bench.py <fumola-mono.wasm>
import os, re, subprocess, sys, statistics, json
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
WASM = sys.argv[1]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
ROUNDS = int(os.environ.get("ROUNDS", "3"))
NODE = ["node", os.path.join(HERE, "mono-dyn.mjs"), WASM]  # (the runtime runs in a worker, with a large stack)
MS = "fumola/examples/mergeSort/mergeSort.fumola"
CASES = [
    # (the tiny examples: one element a node, under a second of work)
    ("tiny: size 23 to 24", "exampleMergeSort", "generateSceneFullDemand(10, 23, null)", "generateSceneFullDemand(10, 24, null)"),
    ("tiny: removed cell 13 to 14", "examplePairMergeSortTypicalCell", "let removed = 13;", "let removed = 14;"),
    # (Matthew, 2026-12-10: with chunking and larger inputs) report 87's chunked sort, called from mergeSort.fumola
    ("chunked: size 1,000 to 1,001, K = 6", "chunkedSort1000", "chunkedSort(10, 1000, 6, null)", "chunkedSort(10, 1001, 6, null)"),
    ("chunked: size 10,000 to 10,001, K = 9", "chunkedSort10000", "chunkedSort(10, 10000, 9, null)", "chunkedSort(10, 10001, 9, null)"),
    ("chunked: removed element 4,321 to 4,322 of 10,000, K = 9", "chunkedRemove10000", "chunkedSort(10, 10000, 9, ?4321)", "chunkedSort(10, 10000, 9, ?4322)"),
    # (^report(88): one example for each comparator, the size by one)
    ("by nat: size 1,000 to 1,001, K = 6", "chunkedSortNat1000", "chunkedSortWith(10, 1000, 6, null, natOf, natLe)", "chunkedSortWith(10, 1001, 6, null, natOf, natLe)"),
    ("by record: size 1,000 to 1,001, K = 6", "chunkedSortRecord1000", "chunkedSortWith(10, 1000, 6, null, recordOf, recordLe)", "chunkedSortWith(10, 1001, 6, null, recordOf, recordLe)"),
    ("by point: size 1,000 to 1,001, K = 6", "chunkedSortPoint1000", "chunkedSortWith(10, 1000, 6, null, pointOf, pointLe)", "chunkedSortWith(10, 1001, 6, null, pointOf, pointLe)"),
    ("by seq16: size 1,000 to 1,001, K = 6", "chunkedSortSeq161000", "chunkedSortWith(10, 1000, 6, null, seq16Of, seqLe)", "chunkedSortWith(10, 1001, 6, null, seq16Of, seqLe)"),
    ("by seq128: size 1,000 to 1,001, K = 6", "chunkedSortSeq1281000", "chunkedSortWith(10, 1000, 6, null, seq128Of, seqLe)", "chunkedSortWith(10, 1001, 6, null, seq128Of, seqLe)"),
]
VARIANTS = {"interp": {"FUMOLA_JIT": "0", "MONO_DYN_STACK_MB": "64"}, "dyn": {"FUMOLA_JIT": "1", "FUMOLA_MONO_DYN": "1", "MONO_DYN_STACK_MB": "64"}}
def program(fn):
    return (f'import MS "fumola/examples/mergeSort/mergeSort";\n'
            f'do {{ let t0 = prim "clockMicros" (); let _ = MS.{fn}(); let t1 = prim "clockMicros" (); "example_us " # debug_show (t1 - t0) }}')
def run(v, fn, a, b):
    r = subprocess.run([*NODE, "--log-warn", "eval", program(fn), "-i", *MODS, "--edit", MS, a, b], cwd=ROOT, capture_output=True,
                       text=True, env=dict(os.environ, **VARIANTS[v]), timeout=7200)
    times = [int(x) for x in re.findall(r"example_us (\d+)", r.stdout)]
    mono = re.findall(r"^(MONO\w*) .*?linked (\d+) reused (\d+) link_ms ([\d.]+) in ([\d.]+) ms", r.stderr, re.M)
    if len(times) != 2:
        sys.stderr.write(f"{v} {fn}: exit {r.returncode}, {len(times)} times\n{r.stderr[-2500:]}\n{r.stdout[-800:]}\n")
        return None
    return times, mono
med = lambda xs: statistics.median(xs) if xs else float("nan")
for name, fn, a, b in CASES:
    res = {v: [] for v in VARIANTS}
    for rnd in range(ROUNDS):
        for v in (list(VARIANTS) if rnd % 2 == 0 else list(VARIANTS)[::-1]):
            x = run(v, fn, a, b)
            if x: res[v].append(x)
    out = {"case": name, "example": fn}
    for v, rs in res.items():
        out[v] = {"first_ms": med([t[0] for t, _ in rs]) / 1e3, "after_edit_ms": med([t[1] for t, _ in rs]) / 1e3, "runs": len(rs)}
        if v == "dyn" and rs and rs[-1][1]:
            out[v]["link"] = [{"run": m[0], "linked": int(m[1]), "reused": int(m[2]), "link_ms": float(m[3])} for m in rs[-1][1]]
    print(json.dumps(out), flush=True)
