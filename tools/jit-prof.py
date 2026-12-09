#!/usr/bin/env python3
# ^ticket(1004) M4: where a compiled repair's time goes. Runs report 87's bench program mixed with FUMOLA_JIT_PROF=1
# (fumola-mixed counts self time by what runs, cut at every clock read the program makes), and splits each timed
# interval: plain sort, build, and each repair (to the sorted stream of chunks). Also runs it unprofiled, for the
# profiler's own cost.
#   python3 tools/jit-prof.py target/release/fumola-mixed 10000:6,16 1000:4
import os, random, re, statistics, subprocess, sys
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN = sys.argv[1]
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "20"))
NAMES = ["interp", "wasm", "import", "deleg", "mcall", "dot", "var", "primcall", "compile"]

def run(prog, jit, prof):
    env = dict(os.environ, FUMOLA_JIT="1" if jit else "0", FUMOLA_JIT_PROF="1" if prof else "0")
    r = subprocess.run([BIN, "--log-warn", "eval", prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True, env=env, timeout=3600)
    reps = [tuple(int(x) for x in t.split(", ")) for t in re.findall(r"\((\d+(?:, \d+){5})\)", r.stdout)]
    global NAMES
    nm = re.search(r"PROF_NAMES (\S*)", r.stderr)
    if nm:
        NAMES = nm.group(1).split(",")
    m = re.search(r"PROF_SNAPS (\S*)", r.stderr)
    snaps = [[int(x) for x in row.split(",")] for row in m.group(1).split(";")] if m and m.group(1) else []
    tot = re.search(r"PROF_MS .*", r.stderr)
    return reps, snaps, tot.group(0) if tot else "", r.returncode

def diff(a, b):
    return [y - x for x, y in zip(a, b)]

def show(label, parts):
    t = sum(parts)
    # each import's own category ("i:<name>") summed as "import", then listed apart, largest first
    agg, imps = {}, []
    for n, v in zip(NAMES, parts):
        if n.startswith("i:"):
            agg["import"] = agg.get("import", 0) + v
            if v > 0: imps.append((v, n[2:]))
        else:
            agg[n] = agg.get(n, 0) + v
    cells = " ".join(f"{n}={v / 1e3:.2f}ms({100 * v / max(t, 1):.0f}%)" for n, v in agg.items() if v > 0)
    print(f"  {label}: total={t / 1e3:.2f}ms {cells}", flush=True)
    if imps:
        print("    imports: " + " ".join(f"{n}={v / 1e3:.2f}ms({100 * v / max(t, 1):.0f}%)" for v, n in sorted(imps, reverse=True)), flush=True)

for spec in sys.argv[2:]:
    size, ks = spec.split(":")
    size = int(size)
    for k in map(int, ks.split(",")):
        which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), COUNT))))
        prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k), which],
                              env=dict(os.environ, STICKY=str(k + 3)), capture_output=True, text=True, check=True).stdout
        for jit in (True, False):
            plain_reps, _, _, rc0 = run(prog, jit, False)
            reps, snaps, tot, rc = run(prog, jit, True)
            mode = "mixed" if jit else "interp"
            print(f"n={size} K={k} {mode} exit={rc0},{rc} clock_reads={len(snaps)} repair_ms unprofiled={statistics.median(r[0] for r in plain_reps) / 1e3 if plain_reps else 0:.2f} profiled={statistics.median(r[0] for r in reps) / 1e3 if reps else 0:.2f} | {tot}", flush=True)
            # the program's clock reads: plain (0,1), native (2,3), build (4,5), then three per removal (t0, tr, t1)
            if len(snaps) < 9:
                continue
            show("plain sort", diff(snaps[0], snaps[1]))
            show("build", diff(snaps[4], snaps[5]))
            rs = [diff(snaps[6 + 3 * i], snaps[7 + 3 * i]) for i in range((len(snaps) - 6) // 3)]
            outs = [diff(snaps[7 + 3 * i], snaps[8 + 3 * i]) for i in range((len(snaps) - 6) // 3)]
            show(f"repair, median of {len(rs)} by category", [statistics.median(r[j] for r in rs) for j in range(len(NAMES))])
            show(f"repair, sum of {len(rs)}", [sum(r[j] for r in rs) for j in range(len(NAMES))])
            show(f"read-out, sum of {len(outs)}", [sum(r[j] for r in outs) for j in range(len(NAMES))])
