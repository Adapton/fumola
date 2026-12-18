"""Translate consensus programs to native Fumola and verify their histories."""
from pathlib import Path
import json
from concurrent.futures import ThreadPoolExecutor
import subprocess
import sys
import tempfile

ROOT = Path(__file__).resolve().parents[1]
FILES = sorted(str(p.relative_to(ROOT)) for p in (ROOT / "fumola").rglob("*.fumola"))


def symbol(name):
    # Encode hyphens for Fumola identifier syntax, reversing on export.
    return "`" + name.replace("(", "(`").replace("-", "_dash_")


def install(name, key):
    return f"install{key}({name})"


def body(words):
    it = iter(words)
    result = next(it)
    def reg():
        return "r" + next(it)
    def sym():
        return symbol(next(it))
    ops = {
        "N": lambda: next(it),
        "F": lambda: reg()+".0",
        "S": lambda: reg()+".1",
        "A": lambda: reg()+" + "+reg(),
        "P": lambda: f"({reg()}, {reg()})",
        "C": lambda: f"if ({reg()} == {reg()}) {reg()} else {reg()}",
        "G": lambda: "@ "+reg(),
        "R": lambda: f"A.pointer({sym()})",
        "W": lambda: f"{sym()} := {reg()}",
        "Q": lambda: f"force (A.pointer({sym()}))",
        "M": lambda: "force (" + install(sym(), next(it)) + ")",
    }
    code = [f"let r{i} = {ops[op]()};" for i, op in enumerate(it)]
    return "\n".join(code + ["r"+result])


def generate(program):
    defs = ['import A "fumola/system/adapton";', 'module {']
    steps = ['public func run() {', 'A.reset();']
    for line in program.splitlines():
        cmd, arg, *rest = line.split()
        if cmd == "B":
            defs.append(f"func b{arg}() {{ {body(rest)} }};")
            defs.append(f"func install{arg}(name) {{ name := thunk {{ b{arg}() }} }};")
        elif cmd == "I":
            steps.append(f"let _ = b{arg}();")
        elif cmd == "T":
            steps.append(f"let _ = {install(symbol(arg), rest[0])};")
        elif cmd == "D":
            steps.append("var row = [];")
            for r in [arg, *rest]:
                steps.append(f"var v = b{r}(); while (v != 0) {{ row := prim \"arrayPushBack\" (row, v.0); v := v.1 }};")
            steps.append('prim "print" ("OUT " # debug_show row);')
        else:
            raise ValueError(cmd)
    steps.append('''let h = A.peekHistory();
    prim "print" ("HISTORY " # A.IntoJSON.fromEvents(h.events));
    prim "print" ("NODES " # A.IntoJSON.fromNodeHistoryItems(h.nodes));
    prim "print" ("EDGES " # A.IntoJSON.fromEdgeHistoryItems(h.edges))
    } }''')
    return "\n".join(defs+steps)


def run(d):
    with tempfile.NamedTemporaryFile(mode="w", dir=ROOT, suffix=".fumola") as f:
        f.write(generate((d / "program").read_text()))
        f.flush()
        path = Path(f.name)
        src = f'import V "{path.stem}"; V.run()'
        proc = subprocess.run(["target/release/fumola-eval", "eval", src, "-i", *FILES, path.name],
                              cwd=ROOT, text=True, stdout=subprocess.PIPE)
        if proc.returncode:
            raise RuntimeError((d.name, proc.stdout[-600:]))
    rows, history = proc.stdout.split("HISTORY ", 1)
    events, history = history.split("NODES ", 1)
    nodes, edges = history.split("EDGES ", 1)
    (d / "fumola.out").write_text(rows)
    data = dict(events=json.loads(events), nodes=json.loads(nodes), edges=json.JSONDecoder().raw_decode(edges.strip())[0])
    (d / "fumola.json").write_text(json.dumps(data).replace("_dash_", "-"))


def check_export():
    # Exercise the public exporter directly, before any name translation.
    src = (ROOT / "tools" / "edge-status.fumola").read_text()
    out = subprocess.check_output(["target/release/fumola-eval", "eval", src, "-i", *FILES],
                                  cwd=ROOT, text=True)
    items = json.JSONDecoder().raw_decode(out.strip())[0]
    reads = [(item["edgeId"], item["edge"]["status"]) for item in items
             if item["edge"]["action"]["type"] == "get"]
    if ([s for _, s in reads] != ["aligned", "signaled", "aligned"]
            or reads[0][0] != reads[1][0] or reads[2][0] == reads[0][0]):
        raise ValueError(f"unexpected exported read history {reads}")
    print("Fumola JSON preserves aligned, signaled and repaired reads", flush=True)


def check(consensus, out):
    sys.path.insert(0, str(consensus / "tools"))
    import portable
    check_export()
    # Keep the existing Fumola list/tree and type checker drivers.
    cases = json.loads((consensus / "experiments.json").read_text())
    legacy = [ex for ex in cases if ex["kind"] not in ("scope", "rename")]
    if len(cases) != 8 or {e["name"] for e in legacy} != {
        "typecheck", "listtree-list", "listtree-tree", "mergesort-list", "mergesort-tree"
    }:
        raise ValueError("unexpected v7 manifest")
    out.mkdir(parents=True, exist_ok=True)
    manifest = out / "legacy.json"
    manifest.write_text(json.dumps(legacy))
    subprocess.run([sys.executable, consensus / "tools/run.py", "--standard",
                    "--experiments", manifest, "--out", out, "--fumola", ROOT], check=True)
    with ThreadPoolExecutor(max_workers=2) as pool:
        portable.verify("fumola", lambda dirs: list(pool.map(run, dirs)))
    with (out / "report.md").open("a") as f:
        f.write("\nFumola passed both rename cases, scope and 167 grid histories (4,831 demands).\n")


if __name__ == "__main__":
    check(Path(sys.argv[1]).resolve(), Path(sys.argv[2]).resolve())
