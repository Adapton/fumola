#!/usr/bin/env python3
# ^ticket(1005): report 87's bench four ways, in ONE job, rounds interleaved: today's compiler (native runtime,
# compiled bodies as separate Wasm modules behind host imports), the runtime as Wasm interpreting (the same monolith,
# FUMOLA_JIT=0), the monolith (runtime and bodies in one Wasm module, no optimizer), and the monolith after
# wasm-opt -O3 (inlining across the old boundary). Counts must agree with today's compiler.
#   ROUNDS=3 python3 tools/mono-bench.py target/release/fumola-mixed mono-out 500:9 1000:10 10000:6,14
import os, random, re, statistics, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
NATIVE, OUT = sys.argv[1], sys.argv[2]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "30")); ROUNDS = int(os.environ.get("ROUNDS", "3"))
WSTACK = os.environ.get("WASM_STACK", str(512 << 20))
def wasm(mod, jit, steps=4, out=None):
    out = out or OUT
    return ["wasmtime", "run", "--dir=.", "-W", "tail-call=y", "-W", f"max-wasm-stack={WSTACK}", "--env", f"FUMOLA_JIT={jit}", "--env", f"FUMOLA_JIT_STEPS={steps}",
            "--env", f"FUMOLA_MONO_MANIFEST={out}/manifest.txt", os.path.join(out, mod)]
# (rung 3, step 4: direct handles; FUMOLA_JIT_STEPS=3 is the step before, in the same builds, for a paired comparison)
VARIANTS = {"native_mixed": ([NATIVE], {"FUMOLA_JIT": "1", "FUMOLA_JIT_STEPS": "4"}), "native_s3": ([NATIVE], {"FUMOLA_JIT": "1", "FUMOLA_JIT_STEPS": "3"}),
            "wasm_interp": (wasm("mono.wasm", 0), {}),
            "mono": (wasm("mono.wasm", 1), {}), "mono_O3": (wasm("mono-O3.wasm", 1, 4), {}), "mono_O3_s3": (wasm("mono-O3.wasm", 1, 3), {}),
            # (rung 3 step 2: step 5, the inlinable fast path for an array's element and size)
            "native_s5": ([NATIVE], {"FUMOLA_JIT": "1", "FUMOLA_JIT_STEPS": "5"}), "mono_O3_s5": (wasm("mono-O3.wasm", 1, 5), {}),
            # (step 6: the same for a tuple's field and an option's content)
            "native_s6": ([NATIVE], {"FUMOLA_JIT": "1", "FUMOLA_JIT_STEPS": "6"}), "mono_O3_s6": (wasm("mono-O3.wasm", 1, 6), {})}
# (rung 3 step 2, the fixed layout for arrays: OLD_NATIVE and OLD_OUT name the builds from before it, timed in the same
# job; ONLY limits the variants; interp_* is the native interpreter, FUMOLA_JIT=0, to 10,000 elements)
if os.environ.get("OLD_NATIVE"):
    VARIANTS["native_old"] = ([os.environ["OLD_NATIVE"]], {"FUMOLA_JIT": "1", "FUMOLA_JIT_STEPS": "4"})
    VARIANTS["interp_old"] = ([os.environ["OLD_NATIVE"]], {"FUMOLA_JIT": "0"})
    VARIANTS["interp"] = ([NATIVE], {"FUMOLA_JIT": "0"})
if os.environ.get("OLD_OUT"):
    VARIANTS["mono_O3_old"] = (wasm("mono-O3.wasm", 1, 4, os.environ["OLD_OUT"]), {})
if os.environ.get("ONLY"):
    VARIANTS = {k: v for k, v in VARIANTS.items() if k in os.environ["ONLY"].split(",")}
def run(cmd, env, prog):
    # (^report(87) Table 19, the monolith beside the hybrid) each run's peak memory, by /usr/bin/time
    timed = ["/usr/bin/time", "-f", "RSS_KB %M"] if os.path.exists("/usr/bin/time") else []
    r = subprocess.run([*timed, *cmd, "--log-warn", "eval", prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True, env=dict(os.environ, **env), timeout=3600)
    rss = re.findall(r"RSS_KB (\d+)", r.stderr)
    head_rss = int(rss[-1]) if rss else 0
    line = (re.findall(r'"chunks .*"', r.stdout) or [""])[-1]
    reps = [tuple(int(x) for x in t.split(", ")) for t in re.findall(r"\((\d+(?:, \d+){5})\)", line)]
    head = {k: int(v) for k, v in re.findall(r"(plain|native|build) (\d+)", line)}
    mono = (re.findall(r"MONO .*", r.stderr) or [""])[-1]
    if not reps:
        sys.stderr.write(f"{cmd[0]} {cmd[-1]}: exit {r.returncode}\n{r.stderr[-1500:]}\n{r.stdout[-400:]}\n")
    head["rss"] = head_rss
    return reps, head, "WRONG" in line, mono
for spec in sys.argv[3:]:
    size, ks = spec.split(":")
    size = int(size)
    for k in map(int, ks.split(",")):
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + 3)), capture_output=True, text=True, check=True).stdout
        res = {v: {"r": [], "s": [], "p": [], "b": [], "n": [], "rss": 0, "counts": None, "wrong": False, "mono": "", "failed": 0} for v in VARIANTS}
        slow = lambda v: v in ("wasm_interp", "interp", "interp_old") and size > int(os.environ.get("INTERP_MAX", "10000"))
        res = {v: x for v, x in res.items() if not slow(v)}
        # (the runtime as Wasm, interpreting, takes minutes a run past 10,000 elements: left out there)
        here = {n: v for n, v in VARIANTS.items() if not slow(n)}
        for _ in range(ROUNDS):
            for name, (cmd, env) in here.items():
                reps, head, wrong, mono = run(cmd, env, prog)
                x = res[name]
                if not reps:
                    x["failed"] += 1
                    continue
                if x["counts"] is None: x["counts"] = [r[1:5] for r in reps]
                x["r"].append(statistics.median(r[0] for r in reps) / 1e3)
                x["s"].append(statistics.median(r[5] for r in reps) / 1e3)   # (the repair alone, to the sorted stream; r[0] adds reading the whole output)
                x["p"].append(head.get("plain", 0) / 1e3); x["b"].append(head.get("build", 0) / 1e3)
                # the program's own arraySort: native in the hybrid, Wasm in the monolith
                x["n"].append(head.get("native", 0) / 1e3); x["rss"] = max(x["rss"], head.get("rss", 0))
                x["wrong"] |= wrong; x["mono"] = mono or x["mono"]
        base = next((x["counts"] for x in res.values() if x["counts"] is not None), None)
        agree = base is not None and all(res[n]["counts"] == base for n in res if res[n]["counts"] is not None)
        cells = " ".join((f"{n} repair={statistics.median(x['r']):.2f} stream={statistics.median(x['s']):.2f} plain={statistics.median(x['p']):.1f} build={statistics.median(x['b']):.1f} native={statistics.median(x['n']):.1f} rss_mb={x['rss'] / 1024:.0f}"
                          if x["r"] else f"{n} failed={x['failed']}") for n, x in res.items())
        print(f"n={size} K={k} rounds={ROUNDS} counts_agree={agree} wrong={any(x['wrong'] for x in res.values())} {cells} | {next((x['mono'] for x in res.values() if x['mono']), '')}", flush=True)
