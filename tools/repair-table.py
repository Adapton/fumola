import os, re, subprocess, sys, time
# ^report(85)'s repair table (085/data/repair-992.txt) for the given sorts: every position at each size, with no sticky
# ancestors (S0) and with sticky level 4 (S4), each run's positions in parts so no one run passes the laptop's 120 s limit;
# each part builds the graph again, and the line keeps the first part's header and root. Lines as the report reads them:
#   S<L> <size> <sort> <secs>s "nodes N cells C root r:(...) p:(...) ..."
#   python3 tools/repair-table.py <out.txt> <sort,sort,...> [sizes, default 50,100,200,500,1000]
OUT, SORTS = sys.argv[1], sys.argv[2].split(",")
SIZES = [int(x) for x in (sys.argv[3] if len(sys.argv) > 3 else "50,100,200,500,1000").split(",")]
HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.join(HERE, "..")
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
PART = 120

def run(st, size, sticky, positions):
    env = dict(os.environ)
    if sticky: env["STICKY"] = str(sticky)
    else: env.pop("STICKY", None)
    prog = subprocess.run([sys.executable, os.path.join(HERE, "repair-sweep.py"), st, str(size), "at:" + ",".join(map(str, positions))],
                          env=env, capture_output=True, text=True, check=True).stdout
    r = subprocess.run(["nice", "-n", "10", "taskset", "-c", "0-1", "timeout", "118", "./target/release/fumola", "--log-warn", "eval",
                        prog, "-i", *MODS], cwd=ROOT, capture_output=True, text=True)
    m = re.findall(r'"nodes .*"', r.stdout)
    if not m: raise SystemExit(f"{st} {size} S{sticky} {positions[0]}..: no answer: " + (r.stdout + r.stderr)[-400:])
    return m[-1].strip('"')

with open(OUT, "w") as out:
    for size in SIZES:
        for sticky in (0, 4):
            for st in SORTS:
                positions = list(range(2, size + 1))
                t0 = time.time(); head = None; rows = []
                for i in range(0, len(positions), PART):
                    line = run(st, size, sticky, positions[i:i + PART])
                    h, rest = line.split(" root ", 1)
                    root, *more = re.findall(r"\d+:\([^)]*\)(?:WRONG)?", rest)
                    if head is None: head = h + " root " + root
                    rows += more
                line = f'S{sticky} {size} {st} {round(time.time() - t0)}s "{head} {" ".join(rows)}"'
                print(line[:150], flush=True)
                out.write(line + "\n"); out.flush()
    out.write("done\n")
