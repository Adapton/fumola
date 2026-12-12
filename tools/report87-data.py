#!/usr/bin/env python3
# ^report(87)'s whole dataset in ONE job on one runner (Matthew, 2026-12-09: smaller tables, one question each, all
# from one set of runs). Every configuration (input size n, chunk level K) runs interpreted (FUMOLA_JIT=0) and
# compiled to Wasm (FUMOLA_JIT=1, every boundary step on), rounds interleaved so a runner's drift falls on both alike.
# One program run gives, on the same input: Fumola's plain merge sort from scratch, Rust's sort (arraySort), the
# first run with the graph (build), and a repair after each of COUNT removals. One JSON line per run, raw times in
# microseconds; the report takes medians.
#   ROUNDS=3 COUNT=30 python3 tools/report87-data.py target/release/fumola-mixed 500:0-10 1000:0-12 10000:2-16 20000:4-18@compiled
# A spec's "@compiled" runs that size compiled only (interpreted, the larger sizes take hours). With RUST_WASM=<the
# runtime built for wasm32-wasip1> and RUST_PROBE=<rust-sort-probe, native> (and <...>.wasm beside it, built for
# wasm32-wasip1), Rust's sorts are timed at every size in the same job (Matthew, 2026-12-09: compare Wasm with Wasm):
# the runtime's arraySort over the bench's values, native and as Wasm, and an ordinary Rust sort of plain integers.
import json, os, random, re, shutil, subprocess, sys, time
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN = sys.argv[1]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
# (^report(88)) SWEEP_GEN=cmp-sweep.py with CMP=<kind> sorts by a comparator written in Fumola; rows then carry "cmp"
GEN = os.environ.get("SWEEP_GEN", "chunk-time-sweep.py"); CMP = os.environ.get("CMP")
COUNT = int(os.environ.get("COUNT", "30")); ROUNDS = int(os.environ.get("ROUNDS", "3"))
# (^report(92), appendix B) symbols at level K + STICKY_ABOVE and up become placeholders, so chunk names stay below it
# (3, report 88's setting); raised, the output tree's left spine has more levels, and a level demand more sizes
STICKY_ABOVE = int(os.environ.get("STICKY_ABOVE", "3"))
GTIME = shutil.which("time") and os.path.exists("/usr/bin/time")

def run(prog, jit):
    cmd = [BIN, "--log-warn", "eval", prog, "-i", *MODS]
    if GTIME:
        cmd = ["/usr/bin/time", "-f", "RSS_KB %M", *cmd]
    t = time.time()
    r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, env=dict(os.environ, FUMOLA_JIT=jit), timeout=3600)
    wall = time.time() - t
    line = (re.findall(r'"(?:dlevel \d+ delems \d+ )?(?:shape \d+ \d+ \d+ )?chunks .*"', r.stdout) or [""])[-1]
    head = {k: int(v) for k, v in re.findall(r"\b(dlevel|delems|chunks|cells|nodes|plain|pmin|ptmin|ptsort|plazy|native|build) (\d+)", line)}
    sh = re.search(r"shape (\d+) (\d+) (\d+)", r.stdout)
    if sh: head.update(leaves=int(sh[1]), depth=int(sh[2]), root_left=int(sh[3]))
    reps = [[int(x) for x in t.split(", ")] for t in re.findall(r"\((\d+(?:, \d+){5})\)", line)]
    rss = re.findall(r"RSS_KB (\d+)", r.stderr)
    return {"ok": bool(reps), "exit": r.returncode, "wrong": "WRONG" in line, "wall_s": round(wall, 2),
            "rss_kb": int(rss[-1]) if rss else None, **head,
            # (Matthew, 2026-12-09: "the output walk!") x[0] runs from the removal to the whole output read into one array
            # (every element: the like-for-like with a sort from scratch); x[5] to the sorted stream forced, every cell
            # (the repair alone: what keeping the output current costs a consumer that reads only part of it)
            "repair_us": [x[0] for x in reps], "stream_us": [x[5] for x in reps], "counts": [x[1:5] for x in reps],
            "err": "" if reps else (r.stdout + r.stderr)[-800:]}

print(json.dumps({"meta": {"rounds": ROUNDS, "count": COUNT, "sha": os.environ.get("GITHUB_SHA", ""), "run": os.environ.get("GITHUB_RUN_ID", ""),
                           "runner": os.environ.get("RUNNER_NAME", ""), "fields": "times in microseconds; counts per repair are (evaluations, reuses, sorted, merged)"}}), flush=True)
SIZES_SEEN = []
for spec in sys.argv[2:]:
    spec, _, only = spec.partition("@")
    size, ks = spec.split(":")
    size = int(size); SIZES_SEEN.append(size)
    # chunk levels: "lo-hi", or a list "6,8,10" (for the largest sizes, the levels near the good ones)
    levels = [int(x) for x in ks.split(",")] if "," in ks or "-" not in ks else list(range(int(ks.split("-")[0]), int(ks.split("-")[1]) + 1))
    modes = (("compiled", "1"),) if only == "compiled" else (("interp", "0"), ("compiled", "1"))
    for k in levels:
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, GEN), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + STICKY_ABOVE)), capture_output=True, text=True, check=True).stdout
        for rnd in range(ROUNDS):
            for mode, jit in modes:
                x = run(prog, jit)
                print(json.dumps({"n": size, "K": k, "mode": mode, "round": rnd, **({"cmp": CMP} if CMP else {}), **({"shape": os.environ["SHAPE"]} if os.environ.get("SHAPE") else {}), **({"demand": int(os.environ["DEMAND"])} if os.environ.get("DEMAND") else {}), **({"frac": os.environ["FRAC"]} if os.environ.get("FRAC") else {}), **({"sticky_above": STICKY_ABOVE} if STICKY_ABOVE != 3 else {}), **({"min": True} if os.environ.get("MIN") else {}), **x}), flush=True)

# ---- Rust's sorts, at every size, in this job
RW, RP = os.environ.get("RUST_WASM"), os.environ.get("RUST_PROBE")
def sort_prog(n):
    return ("import R \"fumola/collections/randomInput\";\ndo {\n"
            "  func vals(a : [(Nat, Nat)], i : Nat, acc : [Nat]) : [Nat] { if (i >= a.size()) acc else vals(a, i + 1, prim \"arrayPushBack\" (acc, a[i].1)) };\n"
            f"  let v = vals(R.generateRandomInput(10, {n}), 0, []);\n"
            "  let t0 = prim \"clockMicros\" (); let s = prim \"arraySort\" v; let t1 = prim \"clockMicros\" ();\n"
            "  \"rustsort \" # debug_show(t1 - t0) # \" \" # debug_show(s.size())\n}")
if RW or RP:
    wstack = os.environ.get("WASM_STACK", str(512 << 20))
    for rnd in range(ROUNDS):
        for n in SIZES_SEEN:
            if RW:
                for target, cmd in (("native", [BIN]), ("wasm", ["wasmtime", "run", "--dir=.", "-W", f"max-wasm-stack={wstack}", RW])):
                    r = subprocess.run([*cmd, "--log-warn", "eval", sort_prog(n), "-i", *MODS], cwd=ROOT, capture_output=True, text=True,
                                       env=dict(os.environ, FUMOLA_JIT="0"), timeout=3600)
                    m = re.search(r"rustsort (\d+) (\d+)", r.stdout)
                    print(json.dumps({"rust": "arraySort", "target": target, "n": n, "round": rnd, "ms": int(m[1]) / 1e3 if m else None,
                                      "sorted": int(m[2]) if m else None, "err": "" if m else (r.stdout + r.stderr)[-400:]}), flush=True)
            if RP and CMP:
                for target, cmd in (("native", [RP]), ("wasm", ["wasmtime", "run", "--env", f"RUST_SORT_KIND={CMP}", RP + ".wasm"])):
                    r = subprocess.run([*cmd, "21", str(n)], cwd=ROOT, capture_output=True, text=True, timeout=3600,
                                       env=dict(os.environ, RUST_SORT_KIND=CMP))
                    m = re.search(r"sort_us=([\d.]+)", r.stdout)
                    print(json.dumps({"rust": "sort_by", "cmp": CMP, "target": target, "n": n, "round": rnd, "ms": float(m[1]) / 1e3 if m else None,
                                      "err": "" if m else (r.stdout + r.stderr)[-400:]}), flush=True)
            elif RP:
                for target, cmd in (("native", [RP]), ("wasm", ["wasmtime", "run", RP + ".wasm"])):
                    r = subprocess.run([*cmd, "201", str(n)], cwd=ROOT, capture_output=True, text=True, timeout=3600)
                    m = re.search(r"sort_us=([\d.]+) sort_unstable_us=([\d.]+)", r.stdout)
                    print(json.dumps({"rust": "ordinary", "target": target, "n": n, "round": rnd, "ms": float(m[1]) / 1e3 if m else None,
                                      "unstable_ms": float(m[2]) / 1e3 if m else None, "err": "" if m else (r.stdout + r.stderr)[-400:]}), flush=True)
