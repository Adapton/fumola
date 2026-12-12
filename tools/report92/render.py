#!/usr/bin/env python3
"""(^ticket(1028); Matthew, 2026-12-12: "there'd be a python script that would generate this report for anyone's computer,
turn-key style ... not the narrative around the plots, but the plots themselves, and the stuff that doesn't change from
machine to machine") Hazel report 92's figures and tables, from the data run.py measured on this machine, with the
report's fixed parts: how the demand works, the setup and the measures. The findings stay in the published report
(matthewhammer.org/hazel/reports/092). Adapted from the report's own generator (hazel-perf-report 092/gen092.py).

  python3 tools/report92/render.py OUT        (reads OUT/data, writes OUT/index.html)"""
import glob, html, json, math, os, statistics as st, subprocess, sys
TOOL = os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0, TOOL)
from panel import panel, key
import style
CSS = style.BASE
HERE = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "report92-out")
updated = subprocess.run(["date", "+%Y-%m-%d %H:%M"], capture_output=True, text=True).stdout.strip()
E = lambda s: html.escape(str(s), quote=True)
TITLE = "Varying Demand for Incremental Sorting Traces"
BLURB = "Hazel report 92's figures and tables, measured on this machine by tools/report92/run.py."
META = json.load(open(os.path.join(HERE, "data", "run.json")))
FUM = "https://github.com/Adapton/fumola"
RUN = META.get("machine", "this machine"); SHA = META["sha"]

# ---- the data: one JSON line per program run (a K, a demand, a round); medians over rounds
# (12-12, Matthew: "what if we use a symbolic encoding of the demand?", "do this level-based stopping approach") a run's
# demand is an M.Demand named by cmp-sweep.py's FRAC (one, frac:F, count:N, all); earlier runs carried an element count d
DORDER = ["one", "frac:0.02", "frac:0.1", "frac:0.25", "frac:0.5", "all"]
def dkey(r): return r.get("frac") or r.get("demand")
def dsort(d): return (DORDER.index(d), 0) if d in DORDER else (len(DORDER), float(d.split(":")[1]) if isinstance(d, str) else d)
rows = []
for f in sorted(glob.glob(os.path.join(HERE, "data", "report92-k*.jsonl"))):
    for l in open(f):
        if l.startswith("{") and '"n"' in l:
            r = json.loads(l)
            if r.get("ok") and not r.get("wrong"): rows.append(r)
bad = []
for f in sorted(glob.glob(os.path.join(HERE, "data", "report92-k*.jsonl"))):
    for l in open(f):
        if l.startswith("{") and '"n"' in l:
            r = json.loads(l)
            if not r.get("ok") or r.get("wrong"): bad.append((r["K"], dkey(r), r.get("round"), r.get("err", "")[-200:]))
KS = sorted({r["K"] for r in rows})
N = rows[0]["n"] if rows else 50000

def cell(k, d):
    rs = [r for r in rows if r["K"] == k and dkey(r) == d]
    if not rs: return None
    rep = [st.median(r["stream_us"][1:]) for r in rs]
    c = {"rounds": len(rs), "plain": st.median(r["plain"] for r in rs) / 1e3, "build": st.median(r["build"] for r in rs) / 1e3,
         "repair": st.median(rep) / 1e3, "root": st.median(r["stream_us"][0] for r in rs) / 1e3,
         "p90": st.median(sorted(r["stream_us"][1:])[int(0.9 * (len(r["stream_us"]) - 1))] for r in rs) / 1e3,
         "evals": st.median(st.median(x[0] for x in r["counts"][1:]) for r in rs),
         "merged": st.median(st.median(x[3] for x in r["counts"][1:]) for r in rs),
         "nodes": st.median(r["nodes"] for r in rs), "chunks": rs[0]["chunks"], "edits": len(rs[0]["stream_us"]) - 1,
         "level": rs[0].get("dlevel"), "elems": st.median(r["delems"] for r in rs) if all("delems" in r for r in rs) else None}
    c["over"] = c["build"] / c["plain"]
    # (Matthew, 2026-12-12) the eager array plain sort over the input's level tree, same chunks, same K, no thunks, where measured
    pt = [r["ptsort"] for r in rs if "ptsort" in r]
    c["ptsort"] = st.median(pt) / 1e3 if pt else None
    c["cross_tree"] = ((c["build"] - c["ptsort"]) / (c["ptsort"] - c["repair"]) if c["ptsort"] > c["repair"] else None) if c["ptsort"] else None
    c["cross"] = (c["build"] - c["plain"]) / (c["plain"] - c["repair"]) if c["plain"] > c["repair"] else None
    return c
DS = sorted({dkey(r) for r in rows if dkey(r) is not None}, key=dsort)
C = {(k, d): cell(k, d) for k in KS for d in DS}
WHY = {8: "the fastest repair", 12: "the soonest crossover"}
R88 = {8: "86 ms per repair, crossover after 3.10 edits", 12: "298 ms per repair, crossover after 2.57 edits"}

# (Matthew, 2026-12-12: "for each DCG plot point for space or time, please give 'overhead' or 'savings' ratio" in its bubble; "never
# show a number below one for overhead or savings --- just invert the ratio and flip the term")
def versus(dcg, plain, what="plain"):
    if not plain or dcg is None: return None
    r = dcg / plain
    return f"overhead {r:.2f}× {what}" if r >= 1 else f"savings {1 / r:.2f}× {what}"
def over(e): return "the first run alone" if e == 0 else f"in total over the {e} edit" + ("" if e == 1 else "s")
def ms(x): return "—" if x is None else (f"{x:,.0f} ms" if x >= 100 else f"{x:.1f} ms" if x >= 1 else f"{x * 1000:.0f} µs")
def secs(y, full=False): return f"{y / 1000:.1f} s" if y >= 1000 or full else f"{y:,.0f} ms"
def cr(x): return "never" if x is None else "at once" if x <= 0 else f"{x:.2f}"
def dlabel(d):
    if isinstance(d, str):
        return {"one": "#one", "all": "#all"}.get(d) or ("#fraction " + d.split(":")[1] if d.startswith("frac:") else "#count " + d.split(":")[1])
    return "all" if d >= N else f"{d:,}"
RAMP = ["#bcd4f6", "#8db5ee", "#5f95e3", "#3874d6", "#1f55b8", "#173a80"]   # (sequential: a darker line demands more)
PLAIN = "#c2410c"
def dcolor(d): return RAMP[min(len(RAMP) - 1, DS.index(d) * len(RAMP) // max(1, len(DS)))] if d in DS else RAMP[-1]

def table(head, body, label, n):
    t = [f'<p class="tcap" id="table-{n}"><b>Table {n}.</b> {label}</p><div class="wrap"><table><tr>' + "".join(f"<th>{h}</th>" for h in head) + "</tr>"]
    for r in body: t.append("<tr>" + "".join(f"<td>{c}</td>" for c in r) + "</tr>")
    return "".join(t) + "</table></div>"

# ---- Figure 1: the algorithm, drawn (made-up sizes): merges below make chunks lazily; the demand's tree takes cells until d
def fig_demand():
    W = 900
    o = [f'<svg class="ill" viewBox="0 0 {W} 300" role="img" aria-label="The prefix tree demands the sorted stream up to the demand’s level">']
    chunks = [(60, "#e0e7ff"), (52, "#e0e7ff"), (66, "#e0e7ff"), (58, "#e0e7ff"), (62, "#f3f4f6"), (55, "#f3f4f6"), (60, "#f3f4f6"), (58, "#f3f4f6")]
    x = 40; y = 200; cut = 3
    for i, (w, _) in enumerate(chunks):
        made = i < cut + 1
        fill = "color-mix(in srgb, #2563eb 20%, var(--paper))" if made else "var(--paper)"
        dash = "" if made else ' stroke-dasharray="4 3"'
        o.append(f'<rect x="{x}" y="{y}" width="{w * 1.4:.0f}" height="34" rx="4" fill="{fill}" stroke="var(--ink)" stroke-opacity="0.5"{dash}/>')
        o.append(f'<text class="small" x="{x + w * 0.7:.0f}" y="{y + 21}" text-anchor="middle">{"chunk " + str(i + 1) if made else "not made"}</text>')
        if i < len(chunks) - 1:
            o.append(f'<text class="small" x="{x + w * 1.4 + 6:.0f}" y="{y + 21}">{"→" if made else "⋯"}</text>')
        x += w * 1.4 + 22
    o.append(f'<text class="small" x="40" y="{y + 56}">the sorted stream: each cell a chunk of about 2^K elements and one thunk for the rest; a cell is made only when something forces the thunk before it</text>')
    # the demand line
    xd = 40 + sum(w * 1.4 + 22 for w, _ in chunks[:cut + 1]) - 30
    o.append(f'<line x1="{xd}" y1="40" x2="{xd}" y2="{y + 40}" stroke="{PLAIN}" stroke-width="2" stroke-dasharray="6 4"/>'
             f'<text class="small" x="{xd + 6}" y="52" fill="{PLAIN}">the demand’s level reached: the tree stops forcing</text>')
    # the prefix tree above chunks 1-4
    xs = []; x = 40
    for w, _ in chunks[:cut + 1]: xs.append(x + w * 0.7); x += w * 1.4 + 22
    a, b = (xs[0] + xs[1]) / 2, (xs[2] + xs[3]) / 2
    root = (a + b) / 2
    for (px, py, cx, cy) in [(a, 130, xs[0], y), (a, 130, xs[1], y), (b, 130, xs[2], y), (b, 130, xs[3], y), (root, 80, a, 130), (root, 80, b, 130)]:
        o.append(f'<line x1="{px:.0f}" y1="{py}" x2="{cx:.0f}" y2="{cy}" stroke="var(--ink)" stroke-opacity="0.45"/>')
    for (px, py, t) in [(a, 130, "node"), (b, 130, "node"), (root, 80, "OutTree")]:
        o.append(f'<circle cx="{px:.0f}" cy="{py}" r="{16 if t == "OutTree" else 9}" fill="color-mix(in srgb, #7c3aed 25%, var(--paper))" stroke="#7c3aed"/>')
    o.append(f'<text class="small" x="{root + 22:.0f}" y="84">the demand’s origin: one named thunk; after each edit the harness forces it again</text>'
             f'<text class="small" x="{root + 22:.0f}" y="102">(each node a named thunk too, so a clean node is reused and only a changed path runs)</text>')
    o.append("</svg>")
    return o and "".join(o)

# ---- Figure 1b (section 2.2): where a demanded prefix stops, counted against by level (made-up levels and sizes)
def fig_stop():
    W, x0, cw, gap = 900, 60, 54, 12
    levels = [8, 8, 9, 8, 10, 8, 9, 8, 8, 11, 8, 9]
    sizes = [5, 4, 6, 5, 4, 6, 5, 5, 4, 6, 5, 4]
    o = [f'<svg class="ill" viewBox="0 0 {W} 470" role="img" aria-label="A demanded prefix stopped by a count of elements, against one stopped at a level boundary">']
    xs = [x0 + i * (cw + gap) for i in range(len(levels))]
    # (a) the count: remaining elements handed to each step, before and after removing one element from chunk 2
    o.append('<text class="lbl" x="20" y="24" font-weight="600">(a) The challenge: a count carried from step to step</text>')
    need = 40; before, after = [], []
    r = need
    for sz in sizes: before.append(r); r = max(0, r - sz)
    r = need
    for i, sz in enumerate(sizes): after.append(r); r = max(0, r - (sz - 1 if i == 1 else sz))
    for i, x in enumerate(xs):
        changed = i == 1
        o.append(f'<rect x="{x}" y="60" width="{cw}" height="30" rx="4" fill="color-mix(in srgb, #2563eb {35 if changed else 14}%, var(--paper))" stroke="var(--ink)" stroke-opacity="0.45"/>')
        o.append(f'<text class="small" x="{x + cw / 2}" y="80" text-anchor="middle">{sizes[i] - (1 if changed else 0)} el.</text>')
        miss = before[i] != after[i]
        o.append(f'<text class="small" x="{x + cw / 2}" y="112" text-anchor="middle">{before[i]}</text>')
        o.append(f'<text class="small" x="{x + cw / 2}" y="130" text-anchor="middle" fill="{"#b91c1c" if miss else "var(--ink)"}" font-weight="{600 if miss else 400}">{after[i]}</text>')
    o.append(f'<text class="small" x="20" y="112" text-anchor="start">before</text><text class="small" x="20" y="130">after</text>')
    o.append(f'<text class="small" x="{x0}" y="50">a demand of 40 elements: each step is handed the elements still needed; one element removed from chunk 2</text>')
    o.append(f'<text class="small" x="{x0}" y="154" fill="#b91c1c">every step after chunk 2 is handed a different number: its memo key changes, it runs again, and so does everything it calls</text>')
    # (b) the level: bars of symbol levels, bounds at L = 9 and L = 10
    top = 200
    o.append(f'<text class="lbl" x="20" y="{top}" font-weight="600">(b) The solution: stop at a level boundary</text>')
    base = top + 210; unit = 34
    def ly(l): return base - (l - 7) * unit
    for L, col, lab in [(9, "#2563eb", "L = 9"), (10, "#7c3aed", "L = 10")]:
        stop = next(i for i, l in enumerate(levels) if i > 0 and l > L)
        xe = xs[stop] - gap / 2
        o.append(f'<rect x="{x0 - 6}" y="{ly(L) - 2}" width="{xe - x0 + 6}" height="{base - ly(L) + 34}" rx="6" fill="{col}" fill-opacity="0.07" stroke="{col}" stroke-opacity="0.6"/>')
        o.append(f'<line x1="{x0 - 6}" y1="{ly(L)}" x2="{xs[-1] + cw}" y2="{ly(L)}" stroke="{col}" stroke-dasharray="5 4"/>')
        o.append(f'<text class="small" x="{xs[-1] + cw + 6}" y="{ly(L) + 4}" fill="{col}">{lab}</text>')
    for i, x in enumerate(xs):
        l = levels[i]
        o.append(f'<rect x="{x + cw / 2 - 7}" y="{ly(l)}" width="14" height="{base - ly(l)}" fill="var(--ink)" fill-opacity="0.28"/>')
        o.append(f'<text class="small" x="{x + cw / 2}" y="{ly(l) - 5}" text-anchor="middle">{l}</text>')
        o.append(f'<rect x="{x}" y="{base}" width="{cw}" height="26" rx="4" fill="var(--paper)" stroke="var(--ink)" stroke-opacity="0.45"/>')
        o.append(f'<text class="small" x="{x + cw / 2}" y="{base + 17}" text-anchor="middle">chunk {i + 1}</text>')
    o.append(f'<text class="small" x="{x0}" y="{base + 50}">each bar a chunk’s symbol level (chunk symbols start at K = 8; each level up is half as likely). A prefix at level L ends before the first chunk above L:</text>')
    o.append(f'<text class="small" x="{x0}" y="{base + 68}">nothing is counted, so removing an element changes only its own chunk’s step; and the prefix at L = 10 holds the one at L = 9, reusing its steps.</text>')
    o.append("</svg>")
    return "".join(o)

# ---- Figures 2 and 3: total time against edits, K fixed, a line per demand size and plain Fumola from scratch
def fig_cross(k, num):
    cs = {d: C[(k, d)] for d in DS if C.get((k, d))}
    if not cs: return f"<p><b>K = {k}: no data yet.</b></p>"
    finite = [c["cross"] for c in cs.values() if c["cross"] is not None]
    span = int(min(40, max(8, math.ceil(1.6 * max(finite)) if finite else 20)))
    step = max(1, span // 10); xs = list(range(0, span + 1, step))
    plain = st.median(c["plain"] for c in cs.values())
    ser = [{"name": "array plain sort, again each edit", "color": PLAIN, "dash": True, "pts": [(e, (e + 1) * plain) for e in xs], "label": "array plain sort"}]
    pts_k = [c["ptsort"] for c in cs.values() if c.get("ptsort")]
    tsort = st.median(pts_k) if pts_k else None
    if tsort: ser.append({"name": f"tree plain sort (eager, no thunks), K = {k}, again each edit", "color": "#a16207", "dash": True, "pts": [(e, (e + 1) * tsort) for e in xs], "label": "tree plain sort"})
    for d, c in cs.items():
        ser.append({"name": f"DCG, demand {dlabel(d)}", "color": dcolor(d), "pts": [(e, c["build"] + e * c["repair"]) for e in xs], "label": dlabel(d),
                    "notes": {e: versus(c["build"] + e * c["repair"], (e + 1) * plain, "the array plain sort") + ("; " + versus(c["build"] + e * c["repair"], (e + 1) * tsort, "the tree plain sort") if tsort else "") + ", " + over(e) for e in xs}})
    k_svg, kh = key([(PLAIN, True, "array plain sort, from scratch after each edit")] + [(dcolor(d), False, f"DCG, demand {dlabel(d)}") for d in cs], x=80, y=14, width=800)
    top = 14 + kh + 40
    svg = panel(80, top, 700, 400, f"K = {k}, {N:,} elements", ser, xs, secs, ylog=False, ylab="total time", xlog=False, xlab="edits (removals)")
    cap = (f"Figure {num}. K = {k} ({WHY.get(k, '')} in report 88 at this size): total time against edits, {N:,} elements, compiled. "
           f"The dashed line sorts again from scratch after every edit (its whole sort, {secs(plain)}, per edit); each solid line is the DCG "
           "at one demand size: its first run with a DCG, then one repair per edit, each ending at the demanded tree forced again. Where a solid line "
           "crosses the dashed one is that demand's crossover (table " + str(num) + "). A darker line demands more. Hover a point for its numbers. "
           f"Data: {RUN}, medians of {cs[next(iter(cs))]['rounds']} rounds.")
    return (f'<figure id="figure-{num}"><svg class="viz" viewBox="0 0 960 {top + 460}" width="100%" role="img" aria-label="Total time against edits at K = {k}, a line per demand">'
            f'{k_svg}{svg}</svg><figcaption>{E(cap)}</figcaption></figure>')

def tab_k(k, num):
    body = []
    for d in DS:
        c = C.get((k, d))
        if not c: continue
        lvl = "—" if d in ("one", "all") or c.get("level") is None else str(c["level"])
        body.append([f"<b>{dlabel(d)}</b>", lvl, f"{c['elems']:,.0f}" if c.get("elems") is not None else "—", ms(c["build"]), f"{c['over']:.2f}", ms(c["repair"]), ms(c["p90"]), ms(c["root"]),
                     f"{c['evals']:,.0f}", f"<b>{cr(c['cross'])}</b>", f"<b>{cr(c['cross_tree'])}</b>" if c.get("ptsort") else "—"])
    plain = st.median(C[(k, d)]["plain"] for d in DS if C.get((k, d))) if body else 0
    return table(["demand", "level L", "elements held", "first run with a DCG", "overhead (÷ plain)", "repair, median", "repair, 90th pct.", "root removal", "evaluations per repair", "crossover (edits)", "crossover vs tree plain sort"], body,
                 f"K = {k}, {N:,} elements, compiled; the array plain sort from scratch, the same input: {ms(plain)}. Each demand’s level L (section 2.2; #one is the first chunk, #all has no bound) and the elements its tree held. Overhead is the first run with a DCG "
                 "÷ plain; a repair is one removal plus the demanded tree forced again (the root removal, the first edit of each run, apart); "
                 "the crossover is the edits after which the first run with a DCG + repairs costs less than sorting again each time (figure " + str(num) + ").", num)

# ---- Figure 4: repair time against demand, both K (log-log), with plain's sort for scale
def fig_repair(num):
    ser = []
    cols = {KS[0]: "#2563eb", KS[-1]: "#7c3aed"} if KS else {}
    for k in KS:
        cs = [(d, C[(k, d)]) for d in DS if C.get((k, d)) and C[(k, d)].get("elems")]
        ser.append({"name": f"repair, K = {k}", "color": cols.get(k, "#2563eb"), "pts": [(c["elems"], c["repair"]) for d, c in cs], "label": f"K = {k}",
                    "notes": {c["elems"]: dlabel(d) + ": " + versus(c["repair"], c["plain"], "one array plain sort") for d, c in cs}})
    if KS:
        p = st.median(C[(k, d)]["plain"] for k in KS for d in DS if C.get((k, d)))
        XS = sorted({x for sr in ser for x, _ in sr["pts"]})
        ser.append({"name": "array plain sort, from scratch", "color": PLAIN, "dash": True, "pts": [(x, p) for x in XS], "label": "array plain sort"})
    if not ser: return ""
    XS = sorted({x for sr in ser for x, _ in sr["pts"]})
    svg = panel(80, 40, 700, 300, "Repair time against demand", ser, XS, lambda y, f=False: ms(y), ylog=True, ylab="median repair", xlog=True, xlab="elements the demanded tree held")
    cap = (f"Figure {num}. The median repair (one removal, then the demanded tree forced again) against how many elements the demanded tree held (each point one demand, #one to #all), both K, "
           f"{N:,} elements, compiled, log–log; the array plain sort from scratch for scale. Hover a point for its numbers.")
    return f'<figure id="figure-{num}"><svg class="viz" viewBox="0 0 960 400" width="100%" role="img" aria-label="Repair time against demand">{svg}</svg><figcaption>{E(cap)}</figcaption></figure>'

# ---- (Matthew, 2026-12-12) the minimum element by reduceUp over the same level tree, beside the sort at d = 1: data/report92-min.jsonl
MROWS = []
_mf = os.path.join(HERE, "data", "report92-min.jsonl")
if os.path.exists(_mf):
    for l in open(_mf):
        if l.startswith("{") and '"n"' in l:
            r = json.loads(l)
            if r.get("ok") and not r.get("wrong"): MROWS.append(r)
MKS = sorted({r["K"] for r in MROWS})
def mcell(k):
    rs = [r for r in MROWS if r["K"] == k]
    if not rs: return None
    c = {"rounds": len(rs), "plain": st.median(r["plain"] for r in rs) / 1e3, "pmin": st.median(r["pmin"] for r in rs) / 1e3,
         "build": st.median(r["build"] for r in rs) / 1e3, "repair": st.median(st.median(r["stream_us"][1:]) for r in rs) / 1e3,
         "root": st.median(r["stream_us"][0] for r in rs) / 1e3, "evals": st.median(st.median(x[0] for x in r["counts"][1:]) for r in rs),
         "nodes": st.median(r["nodes"] for r in rs), "chunks": rs[0]["chunks"]}
    c["cross_sort"] = (c["build"] - c["plain"]) / (c["plain"] - c["repair"]) if c["plain"] > c["repair"] else None
    c["cross_scan"] = (c["build"] - c["pmin"]) / (c["pmin"] - c["repair"]) if c["pmin"] > c["repair"] else None
    # (Matthew, 2026-12-12) the plain min by direct recursion over halves, no thunks, where measured
    pt = [r["ptmin"] for r in rs if "ptmin" in r]
    c["ptmin"] = st.median(pt) / 1e3 if pt else None
    c["cross_rec"] = ((c["build"] - c["ptmin"]) / (c["ptmin"] - c["repair"]) if c["ptmin"] > c["repair"] else None) if c["ptmin"] else None
    return c
MC = {k: mcell(k) for k in MKS}
def tab_min(num):
    if not MC: return "<p><b>Being measured.</b></p>"
    body = []
    for k in MKS:
        c = MC[k]; s1 = C.get((k, "one")) or C.get((k, 1))
        body.append([f"<b>{k}</b>", f"{c['chunks']}", ms(c["build"]), ms(c["repair"]), ms(c["root"]), f"{c['evals']:,.0f}", f"<b>{cr(c['cross_scan'])}</b>",
                     f"<b>{cr(c['cross_rec'])}</b>" if c.get("ptmin") else "—",
                     ms(s1["build"]) if s1 else "—", ms(s1["repair"]) if s1 else "—", cr(s1["cross"]) if s1 else "—"])
    pl = st.median(c["plain"] for c in MC.values()); pm = st.median(c["pmin"] for c in MC.values())
    prm = [c["ptmin"] for c in MC.values() if c.get("ptmin")]
    prm_txt = f", and the plain tree reduction, reduceUp with no thunks over the same chunks, at each row’s K (about {ms(st.median(prm))} at K = 8 to 12)" if prm else ""
    return table(["K", "chunks", "first run with a DCG", "repair, median", "root removal", "evaluations per repair", "crossover vs plain scan", "crossover vs plain tree reduction, same K",
                  "sort #one: first run with a DCG", "sort #one: repair", "sort #one: crossover"], body,
                 f"The minimum element by reduceUp over the input’s level tree of chunks, {N:,} elements, compiled, against the plain ways to find the minimum element from scratch on the same input: a plain scan ({ms(pm)}){prm_txt}; and beside it the DCG sort demanding one chunk (#one), the only demand it answers. "
                 "The last three columns repeat the sort’s numbers at #one (tables 2 and 3), where measured. “never”: a repair costs as much as the baseline itself.", num)
def fig_min(num):
    if not MC: return ""
    k = min(MC, key=lambda k: MC[k]["repair"]); c = MC[k]
    xs = list(range(0, 11)); pl = c["plain"]; pm = c["pmin"]
    ser = [{"name": "plain scan for the minimum element, again each edit", "color": "#6b7280", "dash": True, "pts": [(e, (e + 1) * pm) for e in xs], "label": "plain scan"},
           ] + ([{"name": f"plain tree reduction (reduceUp, no thunks), K = {k}, again each edit", "color": "#a16207", "dash": True, "pts": [(e, (e + 1) * c["ptmin"]) for e in xs], "label": f"plain tree, K = {k}"}] if c.get("ptmin") else []) + [
           {"name": f"DCG minimum element by reduceUp, K = {k}", "color": "#16a34a", "pts": [(e, c["build"] + e * c["repair"]) for e in xs], "label": f"reduceUp, K = {k}",
            "notes": {e: "; ".join(x for x in [versus(c["build"] + e * c["repair"], (e + 1) * pm, "the plain scan"), versus(c["build"] + e * c["repair"], (e + 1) * c["ptmin"], "the plain tree reduction") if c.get("ptmin") else None, versus((c["build"] + e * c["repair"]) / c["plain"], (C[(8, "one")]["build"] + e * C[(8, "one")]["repair"]) / C[(8, "one")]["plain"], "the DCG sort at #one, K = 8 (as ratios to each run's array plain sort)") if C.get((8, "one")) else None] if x) + ", " + over(e) for e in xs}}]
    for kk, col in ((8, RAMP[2]), (12, RAMP[5])):
        s1 = C.get((kk, "one"))
        if s1: ser.append({"name": f"DCG sort, #one, K = {kk}", "color": col, "pts": [(e, s1["build"] + e * s1["repair"]) for e in xs], "label": f"sort #one, K = {kk}",
                           "notes": {e: versus(s1["build"] + e * s1["repair"], (e + 1) * s1["plain"], "the array plain sort, " + over(e)) for e in xs}})
    k_svg, kh = key([(s["color"], s.get("dash", False), s["name"]) for s in ser], x=80, y=14, width=800)
    top = 14 + kh + 40
    svg = panel(80, top, 700, 400, f"The minimum of {N:,} elements (time on a log scale)", ser, xs, secs, ylog=True, ylab="total time", xlog=False, xlab="edits (removals)")
    cap = (f"Figure {num}. Total time against edits for the minimum element, {N:,} elements, compiled: the plain ways to find the minimum element, starting again after every edit (dashed), "
           f"the DCG’s minimum element by reduceUp at its fastest-repairing K ({k}), and the DCG sort demanding one chunk (#one) at K = 8 and 12, the one demand the minimum element answers. Time on a log scale, so the lines near the bottom stay apart. Hover a point for its numbers.")
    # the second panel: reduceUp at each K against the plain scan alone, over more edits, where its crossover is
    xs2 = list(range(0, 25, 2))
    cols = {4: RAMP[0], 6: RAMP[1], 8: RAMP[3], 10: "#16a34a", 12: RAMP[5]}
    ser2 = [{"name": "plain scan for the minimum element, again each edit", "color": "#6b7280", "dash": True, "pts": [(e, (e + 1) * pm) for e in xs2], "label": "plain scan"}]
    if c.get("ptmin"): ser2.append({"name": f"plain tree reduction (reduceUp, no thunks), K = {k}, again each edit", "color": "#a16207", "dash": True, "pts": [(e, (e + 1) * c["ptmin"]) for e in xs2], "label": f"plain tree, K = {k}"})
    for kk in MKS:
        cc = MC[kk]; ser2.append({"name": f"reduceUp, K = {kk}", "color": cols.get(kk, "#16a34a"), "pts": [(e, cc["build"] + e * cc["repair"]) for e in xs2], "label": f"K = {kk}",
                                  "notes": {e: versus(cc["build"] + e * cc["repair"], (e + 1) * cc["pmin"], "the plain scan") + ((("; " + versus(cc["build"] + e * cc["repair"], (e + 1) * cc["ptmin"], "the plain tree reduction")) if cc.get("ptmin") else "") + ", " + over(e)) for e in xs2}})
    k2, kh2 = key([(x["color"], x.get("dash", False), x["name"]) for x in ser2], x=80, y=14, width=800)
    top2 = 14 + kh2 + 40
    svg2 = panel(80, top2, 700, 400, "The minimum element by reduceUp, against a plain scan", ser2, xs2, secs, ylog=False, ylab="total time", xlog=False, xlab="edits (removals)")
    cap2 = ("Below: the same, the DCG’s minimum element by reduceUp at each K against the plain ways to find the minimum element alone (the scan, and the plain tree reduction), over 24 edits.")
    return (f'<figure id="figure-{num}"><svg class="viz" viewBox="0 0 960 {top + 460}" width="100%" role="img" aria-label="The minimum element: reduceUp against the sort at #one">'
            f'{k_svg}{svg}</svg><svg class="viz" viewBox="0 0 960 {top2 + 460}" width="100%" role="img" aria-label="The minimum element by reduceUp against a plain scan">{k2}{svg2}</svg>'
            f'<figcaption>{E(cap)} {E(cap2)}</figcaption></figure>')

# ---- (Matthew, 2026-12-12) memory over a series of kept edits: data/report92-mem.jsonl (tools/mem-sweep.py), each approach its
# own process, each removal kept (no scratch): per edit the time, the graph's nodes and the resident memory
MEM = []
_mm = os.path.join(HERE, "data", "report92-mem.jsonl")
if os.path.exists(_mm):
    for l in open(_mm):
        if '"arm"' in l:
            r = json.loads(l)
            if r.get("ok"): MEM.append(r)
ARMS = []
for r in MEM:
    a = (r["arm"], r["K"])
    if a not in ARMS: ARMS.append(a)
def arm_series(a, f):
    """the arm's per-edit values (edit 0: after the first run), the median over its rounds"""
    rs = [r for r in MEM if (r["arm"], r["K"]) == a]
    if not rs: return []
    n = min(len(r["edits"]) for r in rs)
    out = [(0, st.median(f(r, None) for r in rs))]
    for i in range(n): out.append((i + 1, st.median(f(r, r["edits"][i]) for r in rs)))
    return out
ARM_COL = {("plain", 8): PLAIN, ("sort one chunk", 8): RAMP[1], ("sort fraction 0.25", 8): RAMP[3], ("sort all", 8): RAMP[5], ("sort all", 12): "#7c3aed", ("least", 8): "#16a34a",
           ("sort d=1", 8): RAMP[1], ("sort d=12500", 8): RAMP[3], ("sort d=all", 8): RAMP[5], ("sort d=all", 12): "#7c3aed"}
ARM_DEMAND = {"sort one chunk": "#one", "sort fraction 0.25": "#fraction 0.25", "sort all": "#all"}
def arm_name(a):
    if a[0] == "plain": return "array plain sort, again each edit"
    if a[0] == "least": return f"DCG minimum element by reduceUp, K = {a[1]}"
    return "DCG sort, demand " + (ARM_DEMAND.get(a[0]) or a[0].replace("sort d=", "d = ")) + f", K = {a[1]}"
def fig_mem(num):
    if not MEM: return "<p><b>Being measured.</b></p>"
    mb = lambda r, e: (e[2] if e else r["rss0"]) / 1024
    nodes = lambda r, e: (e[1] if e else r.get("nodes", 0)) if r["arm"] != "plain" else 0
    def cumt(a):
        rs = [r for r in MEM if (r["arm"], r["K"]) == a]; n = min(len(r["edits"]) for r in rs)
        first = st.median((r["plain"] if r["arm"] == "plain" else r["build"]) for r in rs) / 1e3
        out, tot = [(0, first)], first
        for i in range(n): tot += st.median(r["edits"][i][0] for r in rs) / 1e3; out.append((i + 1, tot))
        return out
    plain_mb = dict(arm_series(("plain", 8), mb)); plain_t = dict(cumt(("plain", 8))) if ("plain", 8) in ARMS else {}
    # (Matthew, 2026-12-12) the minimum element compares only with the sort at d = 1, the one demand it answers; the sorts with the array plain sort
    ONE = ("sort one chunk", 8) if ("sort one chunk", 8) in ARMS else ("sort d=1", 8)
    d1_mb = dict(arm_series(ONE, mb)) if ONE in ARMS else {}; d1_t = dict(cumt(ONE)) if ONE in ARMS else {}
    def note(v, base, x, unit, who="the array plain sort"):
        b = base.get(x); return versus(v, b, who + unit + (", after the first run alone" if x == 0 else f", after the {x} edit" + ("" if x == 1 else "s"))) if b else None
    def note_for(a, v, x, kind):
        if a[0] == "least": return note(v, d1_mb if kind == "m" else d1_t, x, "'s memory" if kind == "m" else ", in total", "the DCG sort at #one")
        return note(v, plain_mb if kind == "m" else plain_t, x, "'s memory" if kind == "m" else ", in total")
    parts, y0, keys = [], 14, []
    k_svg, kh = key([(ARM_COL.get(a, "#888"), a[0] == "plain", arm_name(a)) for a in ARMS], x=80, y=14, width=800)
    top = 14 + kh + 40
    every = lambda pts: [p for p in pts if p[0] % 10 == 0 or p[0] == 1]
    ser_m = [{"name": arm_name(a), "color": ARM_COL.get(a, "#888"), "dash": a[0] == "plain", "pts": every(arm_series(a, mb)),
              "notes": {x: note_for(a, v, x, "m") for x, v in every(arm_series(a, mb))} if a[0] != "plain" else {}} for a in ARMS]
    xs = [p[0] for p in ser_m[0]["pts"]]
    p1 = panel(80, top, 700, 360, "Resident memory after each edit", ser_m, xs, lambda y, f=False: f"{y:,.0f} MB", ylog=False, ylab="resident memory", xlog=False, xlab="edits (removals, each kept)")
    ser_t = [{"name": arm_name(a), "color": ARM_COL.get(a, "#888"), "dash": a[0] == "plain", "pts": every(cumt(a)),
              "notes": {x: note_for(a, v, x, "t") for x, v in every(cumt(a))} if a[0] != "plain" else {}} for a in ARMS]
    top2 = top + 460
    p2 = panel(80, top2, 700, 360, "Total time over the edits, each kept", ser_t, xs, secs, ylog=False, ylab="total time", xlog=False, xlab="edits (removals, each kept)")
    rounds = st.median(r["round"] for r in MEM) * 2 + 1
    cap = (f"Figure {num}. Each approach over a series of {len(xs) and max(xs)} removals, each kept (no scratch: each repair starts from the last), {N:,} elements, compiled, each approach its own process "
           "(tools/mem-sweep.py). Top: the process’s resident memory after the first run (0) and after each edit. Bottom: the total time so far, the first run and every edit. "
           "The array plain sort, dashed, sorts the whole input again after each edit and keeps only its latest result. Hover a point for its numbers, and a DCG point for its overhead or savings against the array plain sort at the same edit.")
    return (f'<figure id="figure-{num}"><svg class="viz" viewBox="0 0 960 {top2 + 440}" width="100%" role="img" aria-label="Memory and total time over a series of kept edits">'
            f'{k_svg}{p1}{p2}</svg><figcaption>{E(cap)}</figcaption></figure>')

TEXT = json.load(open(os.path.join(TOOL, "text.json")))
T = lambda k: TEXT.get(k, "")
LISTING = open(os.path.join(HERE, "data", "listing.fumola")).read()
mach = E(META.get("machine", "")); when = E(META.get("when", updated))
CODE_LINK = f'<a href="{FUM}/commit/{SHA}"><code>{SHA[:10]}</code></a>'

body = f'''<body><main>
<p class="series">Fumola · <code>tools/report92</code> · {when} · after <a href="https://matthewhammer.org/hazel/reports/092/">Hazel report 92</a></p>
<h1>{TITLE}: this machine’s figures</h1>
<p class="main-idea">The figures and tables of <a href="https://matthewhammer.org/hazel/reports/092/">Hazel report 92</a>, measured on <b>{mach}</b> by <code>tools/report92/run.py</code>{" (quick: " + E(META.get("quick")) + ")" if META.get("quick") else ""}, with the parts of the report that do not change from machine to machine. The findings, and what they mean, are in the report. Code: <a href="{FUM}/commit/{SHA}"><code>{SHA[:10]}</code></a>; <a href="code.html">the code measured, with notes</a>.</p>
<h2 id="method">1. The method</h2>
{T("method")}
<figure id="figure-1">{fig_demand()}<figcaption>Figure 1. The algorithm, drawn (made-up sizes). The merge sort’s output is a lazy stream of sorted chunks. The demand is a level tree built over that stream, which forces cells only up to the demand’s level, so the merges below make only the chunks the prefix needs. The tree is one named thunk, OutTree: the first run with a DCG ends at it forced, and so does every repair.</figcaption></figure>
<h3 id="demand">Caching demand with various depth</h3>
{T("cache")}
<figure id="figure-1b">{fig_stop()}<figcaption>Figure 1b. Where a demanded prefix stops (made-up levels and sizes). (a) A prefix by a count of elements: each step was handed the count still needed, so removing one element changed the count handed to every later step. (b) A prefix by level: it ends before the first chunk whose symbol is above a level L, a test on that chunk’s own symbol. The demand only picks L. The prefixes nest. <a href="code.html#demand">The code, with notes</a>.</figcaption></figure>
{T("cache2")}
<h2 id="setup">2. Setup</h2>
{T("setup")}
<pre class="code" data-lang="fumola">{E(LISTING)}</pre>
{T("setup2")}
<h2 id="results">3. This machine’s figures and tables</h2>
<h3 id="k{KS[0] if KS else 8}">3.1 K = {KS[0] if KS else 8}</h3>
{fig_cross(KS[0], 2) if KS else ""}
{tab_k(KS[0], 2) if KS else ""}
<h3 id="k{KS[-1] if KS else 12}">3.2 K = {KS[-1] if KS else 12}</h3>
{fig_cross(KS[-1], 3) if len(KS) > 1 else ""}
{tab_k(KS[-1], 3) if len(KS) > 1 else ""}
<h3 id="repair">3.3 Repair against demand</h3>
{fig_repair(6)}
<h3 id="least">3.4 The minimum element by reduceUp, against the sort at #one</h3>
{T("least")}
{fig_min(4)}
{tab_min(4)}
<h3 id="memory">3.5 Memory over a series of kept edits</h3>
{T("memory")}
{fig_mem(5)}
{table(["", ""], [["machine", mach], ["code", CODE_LINK], ["when", when], ["runs that failed", str(len(bad))]], "Where the numbers come from.", 1)}
</main></body>'''

EXTRA = """
  .main-idea { border-left: 4px solid var(--accent, #2563eb); padding: 0.4em 0 0.4em 0.9em; margin: 1.2em 0 0.6em; }
  ul.findings { margin-top: 0.3em; } ul.findings li { margin: 0.25em 0; }
  .tcap { margin: 1.2em 0 0.3em; font-size: 0.92em; }
  svg .small, svg text { font-size: 12px; fill: var(--ink); }
  svg .lbl { font-size: 12.5px; }
  svg .grid { stroke: var(--line); stroke-width: 1; }
  .bubble { position: fixed; z-index: 50; pointer-events: none; background: var(--paper); color: var(--ink); border: 1px solid var(--line);
            border-radius: 6px; padding: 8px 12px; font: inherit; font-size: 1rem; line-height: 1.45; box-shadow: 0 2px 10px rgba(0,0,0,0.18); }
  .bubble .sw { display: inline-block; width: 0.75em; height: 0.75em; border-radius: 50%; margin-right: 6px; vertical-align: -1px; }
  .bubble .k { color: var(--muted); }
"""
BUBBLE = style.BUBBLE.replace('b.hidden = false;', 'if (d.n) { var q = document.createElement("div"); q.textContent = d.n; q.style.fontWeight = "600"; b.appendChild(q); } b.hidden = false;', 1)
head = ("<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">\n<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        f"<title>{TITLE}</title>\n<meta name=\"description\" content=\"{E(BLURB)}\">\n<style>" + CSS + EXTRA + "</style>\n</head>\n")
open(os.path.join(HERE, "index.html"), "w", encoding="utf-8").write(head + body.replace("</main></body>", "</main>" + BUBBLE + "</body>"))

json.dump({f"{k}/{d}": C[(k, d)] for k in KS for d in DS if C.get((k, d))}, open(os.path.join(HERE, "data", "cells.json"), "w"), indent=1)
print("wrote", os.path.join(HERE, "index.html") + ";", updated, "cells", len([1 for v in C.values() if v]), "bad runs", len(bad))
