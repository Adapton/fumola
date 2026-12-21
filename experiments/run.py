"""Run one native Fumola example and export the program, answers and history."""
from pathlib import Path
import argparse
import json
import subprocess
import sys

ROOT = Path(__file__).resolve().parents[1]


def run(manifest, name, out):
    out.mkdir(exist_ok=True, parents=True)
    program = subprocess.check_output(
        [sys.executable, Path(__file__).with_name("gen.py"), manifest, name], text=True)
    (out / "program.fumola").write_text(program)
    files = sorted(p.relative_to(ROOT) for p in (ROOT / "fumola").rglob("*.fumola"))
    output = subprocess.check_output(
        [ROOT / "target/release/fumola-eval", "--log-warn", "eval", program, "-i", *files],
        text=True, cwd=ROOT)
    rows, marker, history = output.partition("HISTORY ")
    if not marker:
        raise ValueError("Fumola did not emit a history")
    _, end = json.JSONDecoder().raw_decode(history)
    (out / "fumola.json").write_text(history[:end])
    answers = "".join(line + "\n" for line in rows.splitlines() if line.startswith("OUT "))
    (out / "fumola.out").write_text(answers)
    print(answers, end="")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("manifest", type=Path)
    parser.add_argument("name")
    parser.add_argument("out", type=Path)
    args = parser.parse_args()
    run(args.manifest, args.name, args.out)
