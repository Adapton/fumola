#!/usr/bin/env python3
"""(^ticket(1028); Matthew, 2026-12-12: "there'd be a python script that would generate this report for anyone's computer,
turn-key style ... not the narrative around the plots, but the plots themselves, and the stuff that doesn't change from
machine to machine")

Hazel report 92 (Varying Demand for Incremental Sorting Traces, matthewhammer.org/hazel/reports/092), measured on this
machine: builds fumola-mixed (release), runs the report's three sweeps, and renders a page with every figure and table
and the report's fixed parts (how the demand works, the setup, the measures, the code with notes). The findings, and what
they mean, stay in the report.

  python3 tools/report92/run.py                 # the report's sizes: about 35 minutes of one core's time
  python3 tools/report92/run.py --quick         # a small check: a few minutes
  python3 tools/report92/run.py --out DIR --nice --skip-build
  python3 tools/report92/run.py --render-only --out DIR    # the page again from DIR/data

Then open OUT/index.html (default OUT: report92-out). Needs cargo (Rust nightly, as the repository's CI uses), Python 3.
The sweeps are the same programs the repository's workflows run (demand-sweep.yml, min-sweep.yml, mem-sweep.yml):
tools/cmp-sweep.py generates each bench program; tools/report87-data.py and tools/mem-sweep.py run them."""
import argparse, json, os, platform, resource, subprocess, sys, time

TOOL = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.abspath(os.path.join(TOOL, "..", ".."))
BIN = os.path.join(ROOT, "target", "release", "fumola-mixed")

ap = argparse.ArgumentParser(description=__doc__.split("\n\n")[1], formatter_class=argparse.RawDescriptionHelpFormatter)
ap.add_argument("--out", default="report92-out", help="where the data and the page go (default report92-out)")
ap.add_argument("--quick", action="store_true", help="5,000 elements, one round, a few edits, three demands: a check, not the report's numbers")
ap.add_argument("--n", type=int, help="elements (default 50,000)")
ap.add_argument("--ks", default="8,12", help="chunk levels for the demand sweep (default 8,12)")
ap.add_argument("--demands", help="the demands, space separated (default: one frac:0.02 frac:0.1 frac:0.25 frac:0.5 all)")
ap.add_argument("--rounds", type=int, help="rounds of each sweep (default 3; the memory sweep 2)")
ap.add_argument("--count", type=int, help="removals per run (default 30; the memory sweep 100)")
ap.add_argument("--min-ks", default=None, help="chunk levels for the minimum element (default 4,6,8,10,12)")
ap.add_argument("--skip", default="", help="sweeps to skip, comma separated: demand, min, mem")
ap.add_argument("--skip-build", action="store_true", help="use target/release/fumola-mixed as it is")
ap.add_argument("--render-only", action="store_true", help="no build and no sweeps: render OUT/data again")
ap.add_argument("--nice", action="store_true", help="run the sweeps at a lower priority (nice 10), so the machine stays usable")
a = ap.parse_args()

OUT = os.path.abspath(a.out); DATA = os.path.join(OUT, "data")
os.makedirs(DATA, exist_ok=True)
N = a.n or (5000 if a.quick else 50000)
KS = [int(k) for k in a.ks.split(",")]
DEMANDS = (a.demands or ("one frac:0.25 all" if a.quick else "one frac:0.02 frac:0.1 frac:0.25 frac:0.5 all")).split()
ROUNDS = a.rounds or (1 if a.quick else 3)
COUNT = a.count or (5 if a.quick else 30)
MEM_ROUNDS = a.rounds or (1 if a.quick else 2)
MEM_COUNT = a.count or (10 if a.quick else 100)
MIN_KS = a.min_ks or ("6,8" if a.quick else "4,6,8,10,12")
SKIP = set(x for x in a.skip.split(",") if x)

def say(*x): print("[report92]", *x, flush=True)

def child():
    # (the sweeps recurse deeply: the workflows run them under `ulimit -s unlimited` and RUST_MIN_STACK=1 GiB)
    try: resource.setrlimit(resource.RLIMIT_STACK, (resource.RLIM_INFINITY, resource.RLIM_INFINITY))
    except (ValueError, OSError):
        soft, hard = resource.getrlimit(resource.RLIMIT_STACK)
        try: resource.setrlimit(resource.RLIMIT_STACK, (hard, hard))
        except (ValueError, OSError): pass
    if a.nice: os.nice(10)

# (report 92, appendix B) the sticky level at K + 8, as the report's sweeps run, so a level demand reaches more than three sizes
ENV = dict(os.environ, RUST_MIN_STACK="1073741824", FUMOLA_PERF="1", SHAPE="balanced", CMP="nat", STICKY_ABOVE=os.environ.get("STICKY_ABOVE", "8"))

def run_to(path, cmd, env, append=False):
    t = time.time()
    with open(path, "a" if append else "w") as f:
        r = subprocess.run(cmd, cwd=ROOT, env=env, stdout=f, stderr=subprocess.PIPE, text=True, preexec_fn=child)
    if r.returncode != 0:
        say("failed:", " ".join(cmd)); sys.stderr.write(r.stderr[-2000:]); sys.exit(r.returncode)
    return time.time() - t

def machine():
    cpu = ""
    try:
        cpu = next((l.split(":", 1)[1].strip() for l in open("/proc/cpuinfo") if l.startswith("model name")), "")
    except OSError: pass
    return f"{cpu or platform.processor() or platform.machine()}, {os.cpu_count()} cores, {platform.system()} {platform.release()}"

if not a.render_only:
    if not a.skip_build:
        say("building fumola-mixed (release)")
        subprocess.run(["cargo", "build", "--release", "-p", "fumola_jit", "--features", "run", "--bin", "fumola-mixed"], cwd=ROOT, check=True)
    if not os.path.exists(BIN): sys.exit(f"no {BIN}: build it, or drop --skip-build")
    sha = subprocess.run(["git", "-C", ROOT, "rev-parse", "HEAD"], capture_output=True, text=True).stdout.strip()
    dirty = bool(subprocess.run(["git", "-C", ROOT, "status", "--porcelain", "--", "crates", "fumola", "tools"], capture_output=True, text=True).stdout.strip())
    json.dump({"sha": sha, "dirty": dirty, "machine": machine(), "when": time.strftime("%Y-%m-%d %H:%M %Z"), "n": N,
               "quick": f"{N:,} elements, {ROUNDS} round(s), {COUNT} removals" if a.quick else None},
              open(os.path.join(DATA, "run.json"), "w"), indent=1)
    # the bench programs the page lists, as generated
    gen = lambda env, args, name: open(os.path.join(DATA, name), "w").write(subprocess.run(
        [sys.executable, "tools/cmp-sweep.py", "inductive", str(N), *args, "at:3,77"], cwd=ROOT, env=dict(ENV, **env), capture_output=True, text=True, check=True).stdout)
    gen({"FRAC": "frac:0.25", "STICKY": "20"}, ["12"], "bench-k12-frac0.25.fumola")
    gen({"COMPOUND": "1", "FRAC": "frac:0.25", "STICKY": "16"}, ["8"], "bench-mem-k8-frac0.25.fumola")
    gen({"MIN": "1", "STICKY": "16"}, ["8"], "bench-min-k8.fumola")
    gen({"COMPOUND": "1", "ARM": "plain", "STICKY": "16"}, ["8"], "bench-mem-plain.fumola")
    if "demand" not in SKIP:
        for k in KS:
            path = os.path.join(DATA, f"report92-k{k}.jsonl"); open(path, "w").close()
            for d in DEMANDS:
                say(f"demand sweep: K = {k}, demand {d}, {N:,} elements, {ROUNDS} round(s) of {COUNT} removals")
                s = run_to(path, [sys.executable, "tools/report87-data.py", BIN, f"{N}:{k}@compiled"],
                           dict(ENV, FRAC=d, SWEEP_GEN="cmp-sweep.py", ROUNDS=str(ROUNDS), COUNT=str(COUNT)), append=True)
                say(f"  {s:.0f} s")
    if "min" not in SKIP:
        say(f"minimum-element sweep: K = {MIN_KS}")
        s = run_to(os.path.join(DATA, "report92-min.jsonl"), [sys.executable, "tools/report87-data.py", BIN, f"{N}:{MIN_KS}@compiled"],
                   dict(ENV, MIN="1", SWEEP_GEN="cmp-sweep.py", ROUNDS=str(ROUNDS), COUNT=str(COUNT)))
        say(f"  {s:.0f} s")
    if "mem" not in SKIP:
        say(f"memory sweep: {MEM_COUNT} kept removals, {MEM_ROUNDS} round(s)")
        s = run_to(os.path.join(DATA, "report92-mem.jsonl"), [sys.executable, "tools/mem-sweep.py", BIN, str(N)],
                   dict(ENV, ROUNDS=str(MEM_ROUNDS), COUNT=str(MEM_COUNT)))
        say(f"  {s:.0f} s")

# the setup's listing: the first run of the bench program for #fraction(0.25), K = 12
B = open(os.path.join(DATA, "bench-k12-frac0.25.fumola")).read().split("\n")
i = next(j for j, l in enumerate(B) if "let tb0 = clock" in l); e = next(j for j, l in enumerate(B) if "let tb1 = clock" in l)
open(os.path.join(DATA, "listing.fumola"), "w").write("\n".join(l[2:] if l.startswith("  ") else l for l in B[i:e + 1]) + "\n")
say("rendering")
subprocess.run([sys.executable, os.path.join(TOOL, "render.py"), OUT], check=True)
subprocess.run([sys.executable, os.path.join(TOOL, "code.py"), OUT], check=True, env=dict(os.environ, CODE_COMMIT=json.load(open(os.path.join(DATA, "run.json")))["sha"]))
say("open", os.path.join(OUT, "index.html"))
