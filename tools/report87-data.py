#!/usr/bin/env python3
# ^report(87)'s whole dataset in ONE job on one runner (Matthew, 2026-12-09: smaller tables, one question each, all
# from one set of runs). Every configuration (input size n, chunk level K) runs interpreted (FUMOLA_JIT=0) and
# compiled to Wasm (FUMOLA_JIT=1, every boundary step on), rounds interleaved so a runner's drift falls on both alike.
# One program run gives, on the same input: Fumola's plain merge sort from scratch, Rust's sort (arraySort), the
# first run with the graph (build), and a repair after each of COUNT removals. One JSON line per run, raw times in
# microseconds; the report takes medians.
#   ROUNDS=3 COUNT=30 python3 tools/report87-data.py target/release/fumola-mixed 500:0-10 1000:0-12 10000:2-16
import json, os, random, re, shutil, subprocess, sys, time
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN = sys.argv[1]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "30")); ROUNDS = int(os.environ.get("ROUNDS", "3"))
GTIME = shutil.which("time") and os.path.exists("/usr/bin/time")

def run(prog, jit):
    cmd = [BIN, "--log-warn", "eval", prog, "-i", *MODS]
    if GTIME:
        cmd = ["/usr/bin/time", "-f", "RSS_KB %M", *cmd]
    t = time.time()
    r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, env=dict(os.environ, FUMOLA_JIT=jit), timeout=3600)
    wall = time.time() - t
    line = (re.findall(r'"chunks .*"', r.stdout) or [""])[-1]
    head = {k: int(v) for k, v in re.findall(r"(chunks|cells|nodes|plain|native|build) (\d+)", line)}
    reps = [[int(x) for x in t.split(", ")] for t in re.findall(r"\((\d+(?:, \d+){5})\)", line)]
    rss = re.findall(r"RSS_KB (\d+)", r.stderr)
    return {"ok": bool(reps), "exit": r.returncode, "wrong": "WRONG" in line, "wall_s": round(wall, 2),
            "rss_kb": int(rss[-1]) if rss else None, **head,
            "repair_us": [x[0] for x in reps], "counts": [x[1:5] for x in reps],
            "err": "" if reps else (r.stdout + r.stderr)[-800:]}

print(json.dumps({"meta": {"rounds": ROUNDS, "count": COUNT, "sha": os.environ.get("GITHUB_SHA", ""), "run": os.environ.get("GITHUB_RUN_ID", ""),
                           "runner": os.environ.get("RUNNER_NAME", ""), "fields": "times in microseconds; counts per repair are (evaluations, reuses, sorted, merged)"}}), flush=True)
for spec in sys.argv[2:]:
    size, ks = spec.split(":")
    size = int(size); lo, hi = map(int, ks.split("-"))
    for k in range(lo, hi + 1):
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + 3)), capture_output=True, text=True, check=True).stdout
        for rnd in range(ROUNDS):
            for mode, jit in (("interp", "0"), ("compiled", "1")):
                x = run(prog, jit)
                print(json.dumps({"n": size, "K": k, "mode": mode, "round": rnd, **x}), flush=True)
