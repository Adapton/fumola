#!/usr/bin/env python3
# ^report(92)'s memory over a series of edits (Matthew, 2026-12-12: "plots for memory consumption --- same style as the cross
# over plots (cumulative for each approach, over a series of cumulative edits)"). Each approach is its own process, on the
# same input and the same removals, each removal kept (cmp-sweep.py COMPOUND=1): the plain merge sort sorting again after
# each, and the DCG sorts and the least by reduceUp repaired after each. Per edit: the time (us), the graph's nodes (the
# plain arm: the output's size), the process's resident memory (KiB, prim "rssKb"). One JSON line per approach and round.
#   ROUNDS=2 COUNT=100 python3 tools/mem-sweep.py target/release/fumola-mixed 50000
import json, os, random, re, subprocess, sys, time
HERE = os.path.dirname(os.path.abspath(__file__)); ROOT = os.path.join(HERE, "..")
BIN, N = sys.argv[1], int(sys.argv[2])
MODS = sorted(os.path.join(dp, f)[len(ROOT) + 1:] for dp, _, fs in os.walk(os.path.join(ROOT, "fumola")) for f in fs if f.endswith(".fumola"))
COUNT = int(os.environ.get("COUNT", "100")); ROUNDS = int(os.environ.get("ROUNDS", "2"))
# (12-12, Matthew: "chunk count fraction") the demand a fraction of the chunks, counted in chunks (cmp-sweep.py FRAC)
ARMS = [("plain", 8, {"ARM": "plain"}), ("sort one chunk", 8, {"FRAC": "one"}), ("sort fraction 0.25", 8, {"FRAC": "frac:0.25"}),
        ("sort all", 8, {"FRAC": "all"}), ("sort all", 12, {"FRAC": "all"}), ("least", 8, {"MIN": "1"})]
which = "at:" + ",".join(map(str, sorted(random.Random(7).sample(range(1, N), COUNT))))
print(json.dumps({"meta": {"n": N, "count": COUNT, "rounds": ROUNDS, "sha": os.environ.get("GITHUB_SHA", ""), "run": os.environ.get("GITHUB_RUN_ID", ""),
                           "fields": "edits: [time us, graph nodes (plain: output size), resident memory KiB] per kept removal; rss0 after the first run"}}), flush=True)
for rnd in range(ROUNDS):
    for name, k, env in ARMS:
        e = dict(os.environ, COMPOUND="1", SHAPE="balanced", CMP="nat", STICKY=str(k + int(os.environ.get("STICKY_ABOVE", "3"))), **env)
        prog = subprocess.run([sys.executable, os.path.join(HERE, "cmp-sweep.py"), "inductive", str(N), str(k), which], env=e, capture_output=True, text=True, check=True).stdout
        cmd = ["/usr/bin/time", "-f", "RSS_KB %M", BIN, "--log-warn", "eval", prog, "-i", *MODS]
        t = time.time()
        r = subprocess.run(cmd, cwd=ROOT, capture_output=True, text=True, env=dict(os.environ, FUMOLA_JIT="1"), timeout=3600)
        line = (re.findall(r'"(?:dlevel \d+ delems \d+ )?(?:shape \d+ \d+ \d+ )?chunks .*"', r.stdout) or [""])[-1]
        head = {a: int(b) for a, b in re.findall(r"\b(dlevel|delems|chunks|nodes|plain|build|rss0) (\d+)", line)}
        edits = [[int(x) for x in m.split(", ")] for m in re.findall(r"\((\d+, \d+, \d+)\)", line)]
        peak = re.findall(r"RSS_KB (\d+)", r.stderr)
        print(json.dumps({"arm": name, "K": k, "round": rnd, "ok": len(edits) == COUNT and "WRONG" not in line, "exit": r.returncode, "wall_s": round(time.time() - t, 1),
                          "peak_kb": int(peak[-1]) if peak else None, **head, "edits": edits, "err": "" if edits else (r.stdout + r.stderr)[-600:]}), flush=True)
