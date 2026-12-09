#!/usr/bin/env python3
# ^ticket(1004), shared representation, go/no-go: how much slower is the runtime itself (interpreter, Adapton graph,
# im_rc, bigints) when compiled to Wasm? The same `fumola-eval` (the CLI's eval without the REPL) built native and for wasm32-wasip1 (run by the
# wasmtime CLI), on report 87's bench, in ONE job on one runner, rounds interleaved. Also Rust's sort (the arraySort primitive,
# timed by the program around one call): native, and as Wasm with the rest of the runtime (Matthew, 2026-12-09: compiled
# Fumola runs as Wasm, so comparing it with native Rust is "apples to oranges").
#   ROUNDS=3 python3 tools/runtime-wasm.py target/release/fumola-eval fumola-eval.wasm 1000:4,12 10000:6,16
import os, random, re, statistics, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
NATIVE, WASM = sys.argv[1], sys.argv[2]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "30")); ROUNDS = int(os.environ.get("ROUNDS", "3"))
WSTACK = os.environ.get("WASM_STACK", str(512 << 20))
VARIANTS = {
    "native": [NATIVE],
    "wasm": ["wasmtime", "run", "--dir=.", "-W", f"max-wasm-stack={WSTACK}", WASM],
}

def run(cmd, prog):
    r = subprocess.run([*cmd, "--log-warn", "eval", prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True, timeout=3600)
    line = (re.findall(r'"chunks .*"', r.stdout) or [""])[-1]
    reps = [tuple(int(x) for x in t.split(", ")) for t in re.findall(r"\((\d+(?:, \d+){5})\)", line)]
    head = {k: int(v) for k, v in re.findall(r"(plain|native|build) (\d+)", line)}
    if not reps:
        sys.stderr.write(f"{cmd[0]}: exit {r.returncode}\n{r.stderr[-2000:]}\n{r.stdout[-500:]}\n")
    return reps, head, "WRONG" in line

for spec in sys.argv[3:]:
    size, ks = spec.split(":")
    size = int(size)
    for k in map(int, ks.split(",")):
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + 3)), capture_output=True, text=True, check=True).stdout
        res = {v: {"r": [], "p": [], "b": [], "s": [], "counts": None, "wrong": False} for v in VARIANTS}
        for _ in range(ROUNDS):
            for name, cmd in VARIANTS.items():
                reps, head, wrong = run(cmd, prog)
                x = res[name]
                if not reps:
                    continue
                if x["counts"] is None: x["counts"] = [r[1:5] for r in reps]
                x["r"].append(statistics.median(r[0] for r in reps) / 1e3)
                x["p"].append(head.get("plain", 0) / 1e3); x["b"].append(head.get("build", 0) / 1e3); x["s"].append(head.get("native", 0) / 1e3)
                x["wrong"] |= wrong
        agree = res["native"]["counts"] is not None and res["native"]["counts"] == res["wasm"]["counts"]
        cells = " ".join(f"{n} repair={statistics.median(x['r']):.2f} plain={statistics.median(x['p']):.1f} build={statistics.median(x['b']):.1f} rust_sort={statistics.median(x['s']):.3f}" for n, x in res.items() if x["r"])
        ratio = ""
        if res["native"]["r"] and res["wasm"]["r"]:
            m = lambda n, w: statistics.median(res[n][w])
            ratio = f" wasm_over_native repair={m('wasm','r')/m('native','r'):.2f} plain={m('wasm','p')/max(m('native','p'),1e-9):.2f} build={m('wasm','b')/max(m('native','b'),1e-9):.2f} rust_sort={m('wasm','s')/max(m('native','s'),1e-9):.2f}"
        print(f"n={size} K={k} rounds={ROUNDS} counts_agree={agree} wrong={any(x['wrong'] for x in res.values())} {cells}{ratio}", flush=True)
