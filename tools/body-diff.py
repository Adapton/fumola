import sys, re, difflib
# (^ticket(1007)) why an edit to one constant links several bodies again: FUMOLA_MONO_SHOW=1's stderr, split at the first
# run's summary line (MONO ...); each body linked after the edit, diffed against the most alike body linked before it
text = open(sys.argv[1]).read()
first, _, after = text.partition("\nMONO ")
def bodies(t):
    return dict(re.findall(r"BODY (\w+) BEGIN\n(.*?)\nBODY \1 END", t, re.S))
old, new = bodies(first), bodies(after)
print(f"{len(old)} bodies linked in the first run, {len(new)} after the edit")
for h, w in new.items():
    name = (re.search(r";; source (.*)", w) or [None, "?"])[1]
    best = max(old.items(), key=lambda kv: difflib.SequenceMatcher(None, kv[1], w, autojunk=False).quick_ratio(), default=None)
    print(f"\n=== {h} ({name}, {len(w)} chars)")
    if not best:
        continue
    same_src = [k for k, v in old.items() if v.splitlines()[0] == w.splitlines()[0]]
    print(f"first run, same source: {same_src or 'none'}")
    if same_src:
        best = (same_src[0], old[same_src[0]])
    d = list(difflib.unified_diff(best[1].splitlines(), w.splitlines(), f"before {best[0]}", f"after {h}", n=1, lineterm=""))
    print("\n".join(d[:40]) + (f"\n... {len(d) - 40} more diff lines" if len(d) > 40 else ""))
