#!/usr/bin/env python3
# ^ticket(1004) M4: `perf report --stdio --no-children --sort dso,sym` grouped into what the time is spent on: the
# compiled Wasm, wasmtime, the host imports, the adapton graph, the interpreter, persistent values, allocation.
#   perf report -i perf.data --stdio --no-children --sort dso,sym | python3 tools/perf-buckets.py
import re, sys
RULES = [
    ("wasm (compiled code)", r"wasm\[|wasm-function|function\[|\[JIT\]|perf-\d+\.map"),
    ("graph (fumola_semantics::adapton)", r"fumola_semantics::adapton|adapton::"),
    ("host imports (fumola_jit)", r"fumola_jit::"),
    ("wasmtime", r"wasmtime|cranelift"),
    ("drop", r"drop_in_place"),
    ("alloc", r"malloc|free|realloc|__rust_alloc|__rust_dealloc|alloc::alloc|_int_|memcpy|memmove|memset"),
    ("im_rc (persistent maps, vectors)", r"im_rc::"),
    ("bigint", r"num_bigint|num_traits"),
    ("hash", r"hashbrown|hash::|Hasher|sip|fxhash|ahash"),
    ("values (fumola_semantics::value)", r"fumola_semantics::value|fumola_semantics::format"),
    ("interpreter (fumola_semantics::vm_*)", r"fumola_semantics::"),
    ("syntax (fumola_syntax)", r"fumola_syntax::"),
    ("kernel", r"\[kernel|\[k\]"),
]
tot = {}; top = []
for line in sys.stdin:
    m = re.match(r"\s*([\d.]+)%\s+(\S+)\s+\[.\]\s+(.*)$", line) or re.match(r"\s*([\d.]+)%\s+(\S+)\s+(.*)$", line)
    if not m:
        continue
    pct, dso, sym = float(m.group(1)), m.group(2), m.group(3)
    text = dso + " " + sym
    b = next((n for n, r in RULES if re.search(r, text)), "other")
    tot[b] = tot.get(b, 0) + pct
    top.append((pct, b, sym[:140]))
for n, p in sorted(tot.items(), key=lambda x: -x[1]):
    print(f"BUCKET {p:6.2f}% {n}")
for p, b, s in sorted(top, reverse=True)[:45]:
    print(f"TOP {p:6.2f}% [{b}] {s}")
