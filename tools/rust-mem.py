#!/usr/bin/env python3
# ^report(87) Table 19 (Matthew, 2026-12-10: "the peak memory for the Rust sort (no Fumola code)"): Rust's sorts alone,
# each run's peak memory (/usr/bin/time) and its sort's time, native and as Wasm (wasmtime), rounds interleaved:
#   ordinary   slice::sort of n plain integers (crates/rust_sort_probe), no Fumola at all
#   arraysort  the runtime's arraySort over Fumola's values, as Table 19 times it: the input built in Fumola, then sorted
#   input      the same program without the sort: the runtime and its input alone, so arraysort - input is the sort's own
#   plain      Fumola's plain merge sort (the bench's own, no DCG) of the same values, compiled (the hybrid): Fumola code
#              doing the sort, the rung between the runtime's arraySort and the sort with DCG (Table 19)
#   RUST_PROBE=target/release/rust-sort-probe RUST_WASM=<fumola-eval.wasm> python3 tools/rust-mem.py target/release/fumola-mixed 100000 200000
import json, os, re, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN = sys.argv[1]; SIZES = [int(x) for x in sys.argv[2:]]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
RW, RP = os.environ["RUST_WASM"], os.environ["RUST_PROBE"]
ROUNDS = int(os.environ.get("ROUNDS", "3")); WSTACK = os.environ.get("WASM_STACK", str(512 << 20))
WT = ["wasmtime", "run", "--dir=.", "-W", f"max-wasm-stack={WSTACK}"]
PLAIN = """  func mergeInto(l : [Nat], r : [Nat], i : Nat, j : Nat, acc : [Nat]) : [Nat] {
    if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
    else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
    else if (l[i] <= r[j]) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
    else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
  };
  func plainSort(a : [Nat]) : [Nat] {
    if (a.size() <= 1) a else { let (l, r) = prim "arraySplitAt" (a, a.size() / 2); mergeInto(plainSort(l), plainSort(r), 0, 0, []) }
  };
"""
def plain_prog(n):
    return ("import R \"fumola/collections/randomInput\";\ndo {\n"
            "  func vals(a : [(Nat, Nat)], i : Nat, acc : [Nat]) : [Nat] { if (i >= a.size()) acc else vals(a, i + 1, prim \"arrayPushBack\" (acc, a[i].1)) };\n"
            + PLAIN +
            f"  let v = vals(R.generateRandomInput(10, {n}), 0, []);\n"
            '  let t0 = prim "clockMicros" (); let s = plainSort(v); let t1 = prim "clockMicros" (); "rustsort " # debug_show(t1 - t0) # " " # debug_show(s.size())\n}')
def prog(n, sort):
    s = 'let t0 = prim "clockMicros" (); let s = prim "arraySort" v; let t1 = prim "clockMicros" (); "rustsort " # debug_show(t1 - t0) # " " # debug_show(s.size())' if sort \
        else '"rustsort 0 " # debug_show(v.size())'
    return ("import R \"fumola/collections/randomInput\";\ndo {\n"
            "  func vals(a : [(Nat, Nat)], i : Nat, acc : [Nat]) : [Nat] { if (i >= a.size()) acc else vals(a, i + 1, prim \"arrayPushBack\" (acc, a[i].1)) };\n"
            f"  let v = vals(R.generateRandomInput(10, {n}), 0, []);\n  {s}\n}}")
def timed(cmd, env=None):
    r = subprocess.run(["/usr/bin/time", "-f", "RSS_KB %M", *cmd], cwd=ROOT, capture_output=True, text=True, env=dict(os.environ, **(env or {})), timeout=3600)
    rss = re.findall(r"RSS_KB (\d+)", r.stderr)
    return r, int(rss[-1]) if rss else None
print(json.dumps({"meta": {"rounds": ROUNDS, "sha": os.environ.get("GITHUB_SHA", ""), "run": os.environ.get("GITHUB_RUN_ID", "")}}), flush=True)
for rnd in range(ROUNDS):
    for n in SIZES:
        for target, cmd in (("native", [RP]), ("wasm", [*WT, RP + ".wasm"])):
            r, rss = timed([*cmd, "1", str(n)])
            m = re.search(r"(\d+(?:\.\d+)?)", r.stdout.split(n.__str__(), 1)[-1]) if r.stdout else None
            print(json.dumps({"what": "ordinary", "target": target, "n": n, "round": rnd, "rss_kb": rss, "out": r.stdout.strip()[-160:], "exit": r.returncode}), flush=True)
        # Fumola's plain merge sort, compiled, natively (the hybrid, as Table 19's runs)
        r, rss = timed([BIN, "--log-warn", "eval", plain_prog(n), "-i", *MODS], {"FUMOLA_JIT": "1"})
        m = re.search(r"rustsort (\d+) (\d+)", r.stdout)
        print(json.dumps({"what": "plain", "target": "hybrid", "n": n, "round": rnd, "rss_kb": rss, "ms": int(m.group(1)) / 1e3 if m else None,
                          "size": int(m.group(2)) if m else None, "exit": r.returncode, "err": "" if m else (r.stdout + r.stderr)[-300:]}), flush=True)
        for what, sort in (("arraysort", True), ("input", False)):
            for target, cmd in (("native", [BIN]), ("wasm", [*WT, RW])):
                r, rss = timed([*cmd, "--log-warn", "eval", prog(n, sort), "-i", *MODS], {"FUMOLA_JIT": "0"})
                m = re.search(r"rustsort (\d+) (\d+)", r.stdout)
                print(json.dumps({"what": what, "target": target, "n": n, "round": rnd, "rss_kb": rss, "ms": int(m.group(1)) / 1e3 if m else None,
                                  "size": int(m.group(2)) if m else None, "exit": r.returncode, "err": "" if m else (r.stdout + r.stderr)[-300:]}), flush=True)
