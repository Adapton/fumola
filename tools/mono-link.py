#!/usr/bin/env python3
# ^ticket(1005), the monolithic Wasm: link Fumola's runtime (fumola-mono.wasm, wasm32-wasip1) with every body its
# compiler made in a recording run (fumola-mixed with FUMOLA_JIT_DUMP=<dir>: one <hash>.wat a body) into ONE module, so
# compiled code and the runtime call each other directly. Binaryen (wasm-as, wasm-merge, wasm-opt) on the PATH.
#   python3 tools/mono-link.py target/wasm32-wasip1/release/fumola-mono.wasm <dump dir> <out dir>
# Writes <out>/manifest.txt (a body's hash a line; its line number is its id), <out>/mono.wasm (merged, no optimizer)
# and <out>/mono-O3.wasm (wasm-opt -O3 on the merged module: inlining across what was the boundary).
#  - each body's imports ("fumola", "<op>") are renamed ("fumola", "fumola_<op>"): the runtime's exports, by those names
#  - a dispatcher, module "jitbodies", exports jit_run(id, has_arg, arg): a br_table over the bodies, calling one's
#    "entry" with the argument when has_arg, else its "run"; the runtime imports it
import glob, os, subprocess, sys
RT, DUMP, OUT = sys.argv[1], sys.argv[2], sys.argv[3]
FEAT = ["-all"]
os.makedirs(OUT, exist_ok=True)
def run(*cmd):
    r = subprocess.run(cmd, capture_output=True, text=True)
    if r.returncode != 0:
        sys.exit(f"{' '.join(cmd[:3])}...: {r.stderr[-3000:]}")
bodies = sorted(glob.glob(os.path.join(DUMP, "*.wat")))
if not bodies:
    sys.exit("no bodies recorded in " + DUMP)
entries, merge = [], [RT, "fumola"]
for i, f in enumerate(bodies):
    text = open(f).read().replace('(import "fumola" "', '(import "fumola" "fumola_')
    w = os.path.join(OUT, f"b{i}.wat")
    open(w, "w").write(text)
    run("wasm-as", *FEAT, w, "-o", w[:-4] + ".wasm")
    entries.append('(export "entry")' in text)
open(os.path.join(OUT, "manifest.txt"), "w").write("".join(os.path.basename(f)[:-4] + "\n" for f in bodies))
n = len(bodies)
imps = "".join(f'  (import "b{i}" "run" (func $r{i} (result i64)))\n' + (f'  (import "b{i}" "entry" (func $e{i} (param i64) (result i64)))\n' if entries[i] else "") for i in range(n))
def code(i):
    ent = f"(call $e{i} (local.get $a))" if entries[i] else "(unreachable)"
    return f"(return (if (result i64) (local.get $has) (then {ent}) (else (call $r{i}))))"
s = f"(block $L0 (br_table {' '.join(f'$L{i}' for i in range(n))} $default (local.get $id)))" + code(0)
for i in range(1, n):
    s = f"(block $L{i} {s})" + code(i)
# (^ticket(1007)) the runtime also imports jit_compile, for dynamic linking; linked ahead of time, nothing is compiled
disp = (f'(module\n{imps}  (func (export "jit_run") (param $id i32) (param $has i32) (param $a i64) (result i64)\n    (block $default {s}) unreachable)\n'
        '  (func (export "jit_compile") (param i32 i32) (result i32) (i32.const -1)))\n')
open(os.path.join(OUT, "dispatcher.wat"), "w").write(disp)
run("wasm-as", *FEAT, os.path.join(OUT, "dispatcher.wat"), "-o", os.path.join(OUT, "dispatcher.wasm"))
merge += [os.path.join(OUT, "dispatcher.wasm"), "jitbodies"]
for i in range(n):
    merge += [os.path.join(OUT, f"b{i}.wasm"), f"b{i}"]
run("wasm-merge", *FEAT, "--rename-export-conflicts", *merge, "-o", os.path.join(OUT, "mono.wasm"))
run("wasm-opt", *FEAT, "-O3", os.path.join(OUT, "mono.wasm"), "-o", os.path.join(OUT, "mono-O3.wasm"))
for f in ["mono.wasm", "mono-O3.wasm"]:
    print(f, os.path.getsize(os.path.join(OUT, f)), "bytes")
print(n, "bodies,", sum(entries), "with an entry")
