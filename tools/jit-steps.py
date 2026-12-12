#!/usr/bin/env python3
# ^ticket(1004) M4: the boundary changes timed against each other in ONE job, on one runner (FUMOLA_JIT_STEPS=0, 1,
# 2), with the interpreter alongside; rounds interleaved, so a runner's drift falls on every variant alike.
#   ROUNDS=3 python3 tools/jit-steps.py target/release/fumola-mixed 1000:4,12 10000:6,16
import os, random, re, statistics, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN = sys.argv[1]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "30")); ROUNDS = int(os.environ.get("ROUNDS", "3"))
VARIANTS = [("interp", "0", "0"), ("steps0", "1", "0"), ("steps1", "1", "1"), ("steps2", "1", "2"), ("steps3", "1", "3"), ("steps4", "1", "4")]

def run(prog, jit, steps):
    env = dict(os.environ, FUMOLA_JIT=jit, FUMOLA_JIT_STEPS=steps)
    r = subprocess.run([BIN, "--log-warn", "eval", prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True, env=env, timeout=3600)
    line = (re.findall(r'"chunks .*"', r.stdout) or [""])[-1]
    reps = [tuple(int(x) for x in t.split(", ")) for t in re.findall(r"\((\d+(?:, \d+){5})\)", line)]
    head = {k: int(v) for k, v in re.findall(r"(plain|native|build) (\d+)", line)}
    return reps, head, "WRONG" in line

for spec in sys.argv[2:]:
    size, ks = spec.split(":")
    size = int(size)
    for k in map(int, ks.split(",")):
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + 3)), capture_output=True, text=True, check=True).stdout
        res = {v[0]: {"r": [], "p": [], "b": [], "counts": None, "agree": True, "wrong": False} for v in VARIANTS}
        for _ in range(ROUNDS):
            for name, jit, steps in VARIANTS:
                reps, head, wrong = run(prog, jit, steps)
                x = res[name]
                if not reps:
                    x["agree"] = False; continue
                counts = [r[1:5] for r in reps]
                if x["counts"] is None: x["counts"] = counts
                x["r"].append(statistics.median(r[0] for r in reps) / 1e3)
                x["p"].append(head.get("plain", 0) / 1e3); x["b"].append(head.get("build", 0) / 1e3)
                x["wrong"] |= wrong
        base = res["interp"]["counts"]
        agree = all(res[n]["counts"] == base for n in res)
        cells = " ".join(f"{n} repair={statistics.median(x['r']):.2f} plain={statistics.median(x['p']):.1f} build={statistics.median(x['b']):.1f}" for n, x in res.items() if x["r"])
        print(f"n={size} K={k} rounds={ROUNDS} counts_agree={agree} wrong={any(x['wrong'] for x in res.values())} {cells}", flush=True)
