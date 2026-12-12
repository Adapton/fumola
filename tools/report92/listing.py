"""(^ticket(1028)) Listings with notes in the margin, as the Hazel reports' code pages make them (report 87's
gen087_code.py): each cut from this checkout at a commit by git show, each line number a link to GitHub at that commit."""
import html, os, re, subprocess
ROOT = os.path.abspath(os.path.join(os.path.dirname(os.path.abspath(__file__)), "..", ".."))
COMMIT = os.environ.get("CODE_COMMIT") or subprocess.run(["git", "-C", ROOT, "rev-parse", "HEAD"], capture_output=True, text=True, check=True).stdout.strip()
GH = "https://github.com/Adapton/fumola/blob/" + COMMIT + "/"
E = lambda s: html.escape(str(s), quote=True)
def src(path):
    return subprocess.run(["git", "-C", ROOT, "show", f"{COMMIT}:{path}"], capture_output=True, text=True, check=True).stdout.split("\n")

def find(lines, pat, start=0):
    for i in range(start, len(lines)):
        if re.search(pat, lines[i]):
            return i
    raise SystemExit(f"not found at {COMMIT}: {pat}")

def block(lines, pat):
    """(first line, last line), 1-based, of the definition starting at the first line matching `pat`: to its matching
    close brace (braces counted outside comments and strings, which these listings have none of that matter)"""
    i = find(lines, pat); depth = 0; seen = False
    for j in range(i, len(lines)):
        code = lines[j].split("//")[0]
        for ch in code:
            if ch == "{": depth += 1; seen = True
            elif ch == "}": depth -= 1
        if seen and depth <= 0:
            return i + 1, j + 1
    raise SystemExit("unclosed: " + pat)

def dedent(ls):
    pad = min((len(l) - len(l.lstrip()) for l in ls if l.strip()), default=0)
    return [l[pad:] for l in ls]

MARKS = {"same": ("as in the plain sort", "same"), "new": ("only with DCG", "new"), "changed": ("same job, another form", "changed"),
         "timed": ("the clock", "timed"), "": ("", "")}

def listing(path, lines, a, b, lang, segs, title):
    """lines a..b (1-based) of `path`, cut into segments [(first, last, mark, note)] (1-based, inside a..b, in order); the
    lines between segments are shown unmarked, without a note"""
    assert a <= b and all(x <= y for (x, y, _, _) in segs) and all(segs[i][1] < segs[i + 1][0] for i in range(len(segs) - 1)), (path, a, b, [(x, y) for (x, y, _, _) in segs])
    rows, at = [], a
    def row(x, y, mark, note):
        code = "\n".join(dedent_all[x - a: y - a + 1])
        label, cls = MARKS[mark]
        chip = f'<span class="chip {cls}">{E(label)}</span> ' if label else ""
        nums = f'<a class="ln" href="{GH}{path}#L{x}-L{y}" title="lines {x} to {y} on GitHub">{x}–{y}</a>' if y > x else f'<a class="ln" href="{GH}{path}#L{x}">{x}</a>'
        rows.append(f'<div class="seg {cls}"><pre class="code" data-lang="{lang}">{E(code)}</pre>'
                    f'<aside>{nums} {chip}{note}</aside></div>')
    dedent_all = dedent(lines[a - 1: b])
    for (x, y, mark, note) in segs:
        if x > at: row(at, x - 1, "", "")
        row(x, y, mark, note); at = y + 1
    if at <= b: row(at, b, "", "")
    return (f'<div class="listing"><p class="lt"><b>{title}</b> · <a href="{GH}{path}#L{a}-L{b}"><code>{E(path)}</code>, lines {a}–{b}</a></p>'
            + "".join(rows) + "</div>")

