# Hazel report 92, measured on your machine

[Hazel report 92](https://matthewhammer.org/hazel/reports/092/), *Varying Demand for Incremental Sorting Traces*, measures
Fumola's demand-driven merge sort when a program demands only part of the sorted output. This folder measures it again
on your machine and renders a page with every figure and table, and the parts of the report that do not change from
machine to machine: how the demand works, the setup, the measures, and the code with notes in the margin. The findings,
and what they mean, are in the report.

```
python3 tools/report92/run.py            # the report's sizes: about 35 minutes of one core's time
python3 tools/report92/run.py --quick    # 5,000 elements, one round: a few minutes, to check it works
```

Then open `report92-out/index.html`. You need `cargo` (Rust nightly, as this repository's CI uses) and Python 3; nothing
else. The page has no other dependencies: open it from disk.

Options: `--out DIR`, `--nice` (run the sweeps at a lower priority), `--skip-build`, `--skip demand,min,mem`,
`--render-only` (the page again from `DIR/data`), `--n`, `--ks`, `--demands`, `--rounds`, `--count`, `--min-ks`
(`python3 tools/report92/run.py --help`).

What runs is what the report's workflows run (`.github/workflows/demand-sweep.yml`, `min-sweep.yml`, `mem-sweep.yml`):
`tools/cmp-sweep.py` generates each bench program, and `tools/report87-data.py` and `tools/mem-sweep.py` run it with
`target/release/fumola-mixed`, compiled (`FUMOLA_JIT=1`), in Fumola's performance mode (`FUMOLA_PERF=1`). Raw data, one
JSON line per run, is kept in `OUT/data`. Resident memory is read from Linux's `/proc`; elsewhere it reads 0.

Files: `run.py` (build, sweeps, render), `render.py` (the figures and tables), `code.py` (the code page), `panel.py`,
`listing.py`, `style.py` (the report series' plots, listings and style), `text.json` (the fixed text).
