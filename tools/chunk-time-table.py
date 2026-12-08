import os, random, re, subprocess, sys, time
# ^ticket(1003): the chunk-size trade-off in milliseconds. For each input size and chunk level K: the graph a run from
# scratch builds and the process's peak memory, the from-scratch build's time, a native sort's time (the floor), and each
# removal's repair time, from tools/chunk-time-sweep.py. One configuration per process, one process at a time, so each
# runs single-threaded on its own (on a GitHub runner, or the laptop).
#   python3 tools/chunk-time-table.py <out.txt> [quick]
# The sweep's line carries "plain": a plain merge sort in Fumola, no graph, the from-scratch baseline in the same process.
# Each line: <naming> n=<size> K=<K> rss_kb=<peak> wall_s=<s> "<the sweep's line>"; a configuration that fails writes
# its error instead, and the table goes on.
OUT = sys.argv[1]
QUICK = len(sys.argv) > 2 and sys.argv[2] == "quick"
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(HERE, "..")
BIN = os.environ.get("FUMOLA", os.path.join(ROOT, "target", "release", "fumola"))
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
# (size, K, removals): K = 0 is one chunk per element, the fine-grained graph the chunks are measured against; on the
# laptop it did not finish 2,000 elements in 110 s (1.2 GB), so it runs at 500 and 1,000 only
# (Matthew: "we are really trying to see a trend: as we make things more coarse, what happens?") K from fine to one chunk
# for the whole input, where a repair re-sorts everything at once; K = 0 and 1 only where they finish (10,000 at K = 2 took
# 200 s to build and 1.8 GB)
CONFIGS = ([(500, k, 50) for k in range(0, 11)] + [(1000, k, 50) for k in range(0, 13)] + [(10000, k, 100) for k in range(2, 17)]
           + [(100000, k, 40) for k in range(4, 19)])
# MODE=kinds (Carroll's question): 30 removals that cross a chunk boundary and 30 inside a chunk, at each K
MODE = os.environ.get("MODE", "")
if MODE == "kinds":
    CONFIGS = [(1000, k, None) for k in range(1, 11)] + [(10000, k, None) for k in range(2, 15)]
if QUICK:
    CONFIGS = [(2000, k, 10) for k in (0, 4, 8)]
# SIZES=500,1000: only these sizes (one runner a size)
if os.environ.get("SIZES"):
    CONFIGS = [c for c in CONFIGS if str(c[0]) in os.environ["SIZES"].split(",")]
LIMIT = int(os.environ.get("LIMIT", "1800"))

def run(size, k, count):
    which = "kinds:30,30" if count is None else "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, size), count))))
    prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-time-sweep.py"), "inductive", str(size), str(k),
                           which], env=dict(os.environ, STICKY=str(k + 3)),
                          capture_output=True, text=True, check=True).stdout
    cmd = ["/usr/bin/time", "-f", "TIME %M %e", "timeout", str(LIMIT), BIN, "--log-warn", "eval", prog, "-i", *MODS]
    r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True)
    m = re.findall(r'"chunks .*"', r.stdout)
    t = re.findall(r"TIME (\d+) ([\d.]+)", r.stderr)
    rss, wall = (t[-1] if t else ("?", "?"))
    if not m:
        return f'inductive n={size} K={k} rss_kb={rss} wall_s={wall} ERROR ' + repr((r.stdout + r.stderr)[-300:])
    return f'inductive n={size} K={k} rss_kb={rss} wall_s={wall} {m[-1]}'

with open(OUT, "w") as out:
    for size, k, count in CONFIGS:
        line = run(size, k, count)
        print(line[:200], flush=True)
        out.write(line + "\n"); out.flush()
    out.write("done\n")
