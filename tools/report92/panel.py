import math, html
E = lambda s: html.escape(str(s), quote=True)
def panel(ox, oy, w, h, title, series, xs, yfmt, ylog=True, ymin=None, ymax=None, note=None, ylab="value", xlog=True, xlab="elements"):
    """series: dicts {name, color, dash, pts: [(x, y)], label (or None)}; xs: the x ticks (log scale)."""
    allY = [y for sr in series for (_, y) in sr["pts"] if y is not None and y > 0]
    if not allY: return f'<text class="small" x="{ox}" y="{oy + 20}">{E(title)}: no data yet</text>'
    lo = ymin if ymin is not None else min(allY); hi = ymax if ymax is not None else max(allY)
    if ylog:
        lo = 10 ** math.floor(math.log10(max(lo, 1e-9))); hi = 10 ** math.ceil(math.log10(hi))
        ty = lambda y: oy + h - (math.log10(max(y, lo)) - math.log10(lo)) / (math.log10(hi) - math.log10(lo)) * h
        yt = [10 ** k for k in range(int(round(math.log10(lo))), int(round(math.log10(hi))) + 1)]
    else:
        lo = 0 if ymin is None else ymin
        mag = 10 ** math.floor(math.log10(max(hi - lo, 1e-9)))
        step = next(m * mag / 10 for m in (1, 2, 5, 10, 20, 50) if (hi - lo) / (m * mag / 10) <= 6)   # (1, 2 or 5 times a power of ten)
        hi = math.ceil(hi / step) * step
        ty = lambda y: oy + h - (y - lo) / (hi - lo) * h
        yt = [lo + i * step for i in range(int(round((hi - lo) / step)) + 1)]
    if xlog:
        x0, x1 = math.log10(xs[0]), math.log10(xs[-1])
        tx = lambda x: ox + (math.log10(x) - x0) / (x1 - x0) * w
    else:
        tx = lambda x: ox + (x - xs[0]) / (xs[-1] - xs[0]) * w
    out = [f'<text class="lbl" x="{ox}" y="{oy - 10}" font-weight="600">{E(title)}</text>']
    for y in yt:
        out.append(f'<line class="grid" x1="{ox}" x2="{ox + w}" y1="{ty(y):.1f}" y2="{ty(y):.1f}"/><text x="{ox - 6}" y="{ty(y) + 4:.1f}" text-anchor="end">{yfmt(y)}</text>')
    for x in xs:
        out.append(f'<text x="{tx(x):.1f}" y="{oy + h + 16}" text-anchor="middle">{x:,}</text>')
    out.append(f'<text x="{ox + w / 2}" y="{oy + h + 32}" text-anchor="middle">{E(xlab)}</text>')
    labels = []
    for sr in series:
        pts = [(x, y) for (x, y) in sr["pts"] if y is not None]
        if not pts: continue
        d = " ".join(f'{tx(x):.1f},{ty(max(y, lo)):.1f}' for (x, y) in pts)
        dash = ' stroke-dasharray="6 4"' if sr.get("dash") else ""
        out.append(f'<polyline points="{d}" fill="none" stroke="{sr["color"]}" stroke-width="2"{dash}/>')
        notes = sr.get("notes") or {}   # (an optional line more per point, for its bubble: ^report(92)'s overhead or savings)
        for (x, y) in pts:
            nt = notes.get(x)
            out.append(f'<circle cx="{tx(x):.1f}" cy="{ty(max(y, lo)):.1f}" r="4" fill="{sr["color"]}" stroke="var(--paper)" stroke-width="2" '
                       f'data-s="{E(title.split(":")[0] + " · " + sr["name"])}" data-x="{x:,}" data-y="{yfmt(y, True)}" data-xl="{E(xlab)}" data-yl="{E(ylab)}" data-c="{sr["color"]}"'
                       + (f' data-n="{E(nt)}"' if nt else "") + '></circle>')
        if sr.get("label"): labels.append([ty(max(pts[-1][1], lo)), sr["label"], tx(pts[-1][0])])
    labels.sort()
    for i in range(1, len(labels)):            # (keep end labels 16px apart)
        if labels[i][0] - labels[i - 1][0] < 16: labels[i][0] = labels[i - 1][0] + 16
    for (y, t, x) in labels:
        out.append(f'<text class="lbl" x="{x + 8:.1f}" y="{y + 4:.1f}">{E(t)}</text>')
    if note: out.append(f'<text x="{ox}" y="{oy + h + 50}">{E(note)}</text>')
    return "".join(out)
def fnum(y, full=False):
    if y == int(y): return f"{int(y):,}"
    return f"{y:,.0f}" if y >= 10 or full else (f"{y:.1f}" if y >= 1 else f"{y:.2f}")
def key(items, x=70, y=14, width=880):
    """A key for a figure's lines (Matthew, 2026-12-10: "add a key, with the style and the description"): items are
    (color, dash, text); each shows a short stretch of its line, with a point, then its text. Returns (svg, height)."""
    out, cx, cy = [], x, y
    for color, dash, text in items:
        w = 58 + 7.2 * len(text)
        if cx + w > x + width and cx > x:
            cx, cy = x, cy + 22
        d = ' stroke-dasharray="6 4"' if dash else ""
        out.append(f'<line x1="{cx}" y1="{cy}" x2="{cx + 34}" y2="{cy}" stroke="{color}" stroke-width="2"{d}/>'
                   f'<circle cx="{cx + 17}" cy="{cy}" r="3.2" fill="{color}"/>'
                   f'<text class="lbl" x="{cx + 42}" y="{cy + 4}">{E(text)}</text>')
        cx += w + 18
    return "".join(out), cy - y + 22
