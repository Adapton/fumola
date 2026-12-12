import os, random, re, subprocess, sys, time
# ^report(85), ^ticket(996): the chunk-stream table (085/data/stream-996.txt), each configuration's removals run in parts
# so no one run passes the laptop's 120 s limit; each part builds the graph again, and the line keeps the first part's
# header and root. STICKY=K+3 throughout, as the report's note says.
#   python3 tools/chunk-stream-table.py <out.txt>
OUT = sys.argv[1]
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(HERE, "..")
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
CONFIGS = ([(nm, 10000, k, 100, 25) for nm in ("inductive", "cartesian") for k in (4, 5, 6)]
           + [(nm, 100000, k, 30, 6) for nm in ("inductive", "cartesian") for k in (7, 8, 9)]
           + [(nm, 10000, 10, 100, 25) for nm in ("inductive", "cartesian")])

def run(nm, size, k, positions):
    prog = subprocess.run([sys.executable, os.path.join(HERE, "chunk-stream-sweep.py"), nm, str(size), str(k),
                           "at:" + ",".join(map(str, positions))], env=dict(os.environ, STICKY=str(k + 3)),
                          capture_output=True, text=True, check=True).stdout
    r = subprocess.run(["nice", "-n", "10", "taskset", "-c", "0-1", "timeout", "118", "./target/release/fumola",
                        "--log-warn", "eval", prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True)
    m = re.findall(r'"chunks .*"', r.stdout)
    if not m:
        raise SystemExit(f"{nm} {size} K={k}: no answer: " + (r.stdout + r.stderr)[-400:])
    return m[-1].strip('"')

with open(OUT, "w") as out:
    for nm, size, k, count, part in CONFIGS:
        positions = sorted(random.Random(7).sample(range(1, size), count))
        t0 = time.time()
        head, rows = None, []
        for i in range(0, count, part):
            line = run(nm, size, k, positions[i:i + part])
            h, rest = line.split(" root ", 1)
            root, *more = re.findall(r"\S+:\([^)]*\)(?:WRONG)?", "root " + rest)
            if head is None:
                head = h + " root " + root
            rows += more
        line = f'{nm} n={size} K={k} secs={round(time.time() - t0)} "{head} {" ".join(rows)}"'
        print(line[:160], flush=True)
        out.write(line + "\n"); out.flush()
    out.write("done\n")
