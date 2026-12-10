#!/usr/bin/env python3
# ^ticket(1004) M4: ^report(87)'s bench run interpreted and mixed (fumola-mixed, FUMOLA_JIT=0 and 1), the same
# program, input and removals; checks that every removal's graph counts agree, and prints the times side by side.
#   python3 tools/jit-bench.py target/release/fumola-mixed 1000:2,4,6 10000:4,6,8 > jit-bench.txt
import os, random, re, statistics, subprocess, sys, time
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN = sys.argv[1]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "20"))

def run(prog, jit):
    t = time.time()
    r = subprocess.run([BIN, "--log-warn", "eval", prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True,
                       env=dict(os.environ, FUMOLA_JIT="1" if jit else "0"), timeout=3600)
    m = re.findall(r'"chunks .*"', r.stdout)
    if not m:
        return None, f"exit {r.returncode}: " + (r.stdout + r.stderr)[-600:], time.time() - t
    return m[-1], r.stderr.strip()[-900:], time.time() - t

def parse(line):
    head = {k: int(v) for k, v in re.findall(r"(plain|native|build) (\d+)", line)}
    reps = [tuple(int(x) for x in t.split(", ")) for t in re.findall(r"\((\d+(?:, \d+){5})\)", line)]
    return head, reps, "WRONG" in line

for spec in sys.argv[2:]:
    size, ks = spec.split(":")
    size = int(size)
    for k in map(int, ks.split(",")):
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + 3)), capture_output=True, text=True, check=True).stdout
        (li, ei, wi), (lm, em, wm) = run(prog, False), run(prog, True)
        if li is None or lm is None:
            print(f"n={size} K={k} ERROR interpreted={ei!r} mixed={em!r}", flush=True)
            continue
        (hi, ri, wrong_i), (hm, rm, wrong_m) = parse(li), parse(lm)
        same = [a[1:5] == b[1:5] for a, b in zip(ri, rm)]
        med = lambda rs, j: statistics.median(r[j] for r in rs) / 1e3
        print(f"n={size} K={k} removals={len(ri)} counts_agree={all(same) and len(ri) == len(rm)} wrong={wrong_i or wrong_m} "
              f"repair_ms interp={med(ri, 0):.2f} mixed={med(rm, 0):.2f} speedup={med(ri, 0) / max(med(rm, 0), 1e-9):.1f} "
              f"repair_to_stream_ms interp={med(ri, 5):.2f} mixed={med(rm, 5):.2f} "
              f"build_ms interp={hi['build'] / 1e3:.1f} mixed={hm['build'] / 1e3:.1f} "
              f"plain_ms interp={hi['plain'] / 1e3:.1f} mixed={hm['plain'] / 1e3:.1f} native_ms={hi['native'] / 1e3:.2f} "
              f"wall_s interp={wi:.1f} mixed={wm:.1f} first_result_ms interp={(hi['plain'] + hi['native'] + hi['build']) / 1e3:.1f} mixed={(hm['plain'] + hm['native'] + hm['build']) / 1e3:.1f} | {em}", flush=True)
