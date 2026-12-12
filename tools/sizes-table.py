#!/usr/bin/env python3
"""(^ticket(1020)) Reads a kept-removals run printed with SIZES=bytes (cmp-sweep.py) and prints, for each component of
the Core and the graph, its entries (and with SIZES=bytes its JSON bytes) after the first kept removal and after the last, and the growth per
removal between them. Components that do not change are listed last."""
import re, sys
text = sys.stdin.read()
# each kept removal: ` P:(t, nodes, rss) sizes [("name", e, b), ...]`
runs = re.findall(r'(\d+):\((\d+), (\d+), (\d+)\) sizes \[(.*?)\]', text.replace('\\"', '"'))
if not runs:
    print("no sizes in:", text[-800:]); sys.exit(1)
rows = []
for p, t, n, rss, body in runs:
    comps = {m[0]: (int(m[1]), int(m[2])) for m in re.findall(r'\("([^"]+)", (\d+), (\d+)\)', body)}
    rows.append((int(p), int(t), int(rss), comps))
first, last = rows[0], rows[-1]
k = len(rows) - 1 or 1
print(f"{len(rows)} kept removals; rss {first[2]} KiB -> {last[2]} KiB ({(last[2]-first[2])/k:+.0f} KiB a removal)")
print(f"{'component':28} {'entries first':>13} {'last':>9} {'/removal':>9} {'bytes first':>12} {'last':>12} {'/removal':>10}")
names = list(first[3])
def growth(nm):
    a, b = first[3].get(nm, (0, 0)), last[3].get(nm, (0, 0))
    return (b[1] - a[1]) / k, (b[0] - a[0]) / k
for nm in sorted(names, key=lambda nm: (-abs(growth(nm)[0]), -abs(growth(nm)[1]), nm)):
    a, b = first[3].get(nm, (0, 0)), last[3].get(nm, (0, 0))
    gb, ge = growth(nm)
    print(f"{nm:28} {a[0]:13} {b[0]:9} {ge:+9.1f} {a[1]:12} {b[1]:12} {gb:+10.0f}")
