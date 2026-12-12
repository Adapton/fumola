#!/usr/bin/env python3
"""(^ticket(1028)) Report 92's code page for tools/report92: the Fumola that run.py measured, cut from this checkout at
the commit it ran (CODE_COMMIT, else HEAD), with the report's notes in the margin. Adapted from the report's own
(hazel-perf-report 092/gen092_code.py).

  python3 tools/report92/code.py OUT        (reads OUT/data's bench programs, writes OUT/code.html)"""
import os, re, sys
TOOL = os.path.dirname(os.path.abspath(__file__)); sys.path.insert(0, TOOL)
HERE = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else "report92-out")
import style
from listing import src, block, find, listing, E, COMMIT, GH, MARKS
EXTRA = style.EXTRA
MARKS["new92"] = ("new in report 92", "new92")
LT, SWP = "fumola/collections/levelTree.fumola", "tools/cmp-sweep.py"
lt, swp = src(LT), src(SWP)
BENCH = open(os.path.join(HERE, "data", "bench-k12-frac0.25.fumola")).read().split("\n")
GEN = "data/bench-k12-frac0.25.fumola"
MINP = open(os.path.join(HERE, "data", "bench-min-k8.fumola")).read().split("\n")
MEMD = open(os.path.join(HERE, "data", "bench-mem-k8-frac0.25.fumola")).read().split("\n")
MEMP = open(os.path.join(HERE, "data", "bench-mem-plain.fumola")).read().split("\n")
VP = "crates/fumola_semantics/src/lib/vm_prim.rs"
vp = src(VP)
def at(lines, pat, start=0): return find(lines, pat, start) + 1
def anchored(h, aid):
    """a listing with an id, so the report can link to it (section 2.2 links to the demand's listings)"""
    return h.replace('<div class="listing">', f'<div class="listing" id="{aid}">', 1)

def generated(lines, a, b, segs, title, file="data/bench-k12-frac0.25.fumola", how="with <code>FRAC=frac:0.25</code> (the demand <code>#fraction(0.25)</code>), K = 12"):
    """a listing of a generated bench program: its line numbers are the generated file's, so not links to GitHub"""
    h = listing(file, lines, a, b, "fumola", segs, title)
    h = re.sub(r'<a class="ln" href="[^"]*"( title="[^"]*")?>', '<span class="ln">', h)
    h = re.sub(r'(<span class="ln">[^<]*)</a>', r"\1</span>", h)
    h = re.sub(r'<a href="[^"]*"><code>' + re.escape(file) + r'</code>, lines (\d+)–(\d+)</a>',
               r'<a href="' + file + r'"><code>the bench program</code>, lines \1–\2</a>, as <a href="' + GH + SWP + r'"><code>tools/cmp-sweep.py</code></a> generates it ' + how, h)
    return h

def bl(pat): return find(BENCH, pat) + 1
m0 = bl(r"func mergeInto\("); p1 = bl(r"func plainSort\(") + 3
tp0, tp1, tb0, tb1 = bl(r"let tp0 = clock"), bl(r"let tp1 = clock"), bl(r"let tb0 = clock"), bl(r"let tb1 = clock")
so, ot = bl(r"let sorted_ = "), bl(r"let outTree_ = ")
o0 = bl(r"let one = func\(p : Nat\)"); o1 = find(BENCH, r"^\s*\}\)\s*$", o0) + 2
rm, tn, tr, t1 = bl(r"M\.chunkRemove\(head, s\)"), bl(r"let treeNow = force outTree_"), bl(r"let tr = clock"), bl(r"let t1 = tr")

up0, _ = block(lt, r"public func chunkStreamTreeUpTo<X>\(")
_, up1 = block(lt, r"func chunkTreeUpToRec<X>\(")
upr = find(lt, r"func chunkTreeUpToRec<X>\(") + 1
ur1 = find(lt, r"let rem1 = ", upr) + 1; ur2 = find(lt, r"chunkTreeUpToRec\(if \(rem1 == 0\)", upr) + 1
# (12-12) the demand said symbolically, and stopped at a level: from the Demand type's comment to chunkStreamTreeUpToLevel
dm0 = find(lt, r"what if we use a symbolic encoding of the demand") + 1
dt = at(lt, r"public type Demand = ")
dl0 = find(lt, r"yes, do this level-based stopping approach") + 1
dlf = at(lt, r"public func demandLevel\(")
_, dl1 = block(lt, r"public func demandLevel\(")
dd0 = find(lt, r"The level tree over what a demand asks for, of a sorted chunk stream whose input had") + 1
_, dd1 = block(lt, r"public func chunkStreamTreeDemand<X>\(")
dv0 = find(lt, r"The level tree over a sorted chunk stream up to \(not including\)") + 1
_, dv1 = block(lt, r"public func chunkStreamTreeUpToLevel<X>\(")
dvc = at(lt, r"chunkTreeRec\(force\(cell\.next\), outLeaf\(cell\.name, cell\.chunk\), \?l\)")
ot0, _ = block(lt, r"public func chunkStreamTree<X>\(")
_, ot1 = block(lt, r"func chunkTreeRec<X>\(")
orr = at(lt, r"func chunkTreeRec<X>\("); olv = at(lt, r"if \(levelLte\(level, parentLevel\)\)", orr)
o1t, o2t = at(lt, r"`orec1 := thunk", orr), at(lt, r"`orec2 := thunk", orr)
bs0, bs1 = block(lt, r"public func balancedChunkSortBy_<X>\(")
br0, br1 = block(lt, r"func balancedChunkRun<X>\(")
cm0, cm1 = block(lt, r"func chunkMergeBy<X>\(")
lf0, lf1 = block(lt, r"func leafSortedBy<X>\(")
cut = find(lt, r"if \(acc\.size\(\) > 0 and chunkBoundary", cm0 - 1) + 1
sd0 = find(swp, r"^# \(\^ticket\(1017\)") + 1; sd1 = find(swp, r"^    DEMAND = \"1\"") + 1

L = []
L.append(generated(BENCH, m0, p1, [
    (m0, m0 + 5, "", "<b>The merge</b> of the array plain sort: compare the heads by <code>le</code>, push the smaller, recur; the rest of a side appended in one step."),
    (m0 + 6, p1, "", "<b>The array plain sort</b>, split by size. Nothing is named or remembered: after an edit it sorts the whole input again. This is the line every crossover is against."),
], "The array plain sort (timed as “array plain sort”)"))
L.append(generated(BENCH, tp0, tb1, [
    (tp0, tp1, "timed", "The array plain sort, timed alone over the input’s values: the whole input, whatever the demand."),
    (tb0, tb0 + 1, "timed", "The first run with DCG starts: the input cut into chunks at level K."),
    (tb0 + 2, tb0 + 2, "new92", "The demand’s level, from <code>#fraction(0.25)</code> and the input’s chunks, printed with the run (<code>dlevel</code>)."),
    (tb0 + 3, so - 1, "timed", "A list of the chunks, and the level tree over it."),
    (so, so, "", "The sort: chunks divided by the <b>balanced cut</b> (report 88’s best practice), merged lazily, a chunk at a time."),
    (so + 1, so + 1, "", "The whole output read into an array. Defined, never forced with a demand set: forcing it would make every merge run."),
    (ot, ot, "new92", "<b>The demand’s origin</b>: a level tree over the sorted stream up to the demand’s level (here <code>#fraction(0.25)</code>), in the named thunk <code>OutTree</code>."),
    (ot + 1, tb1, "timed", "<b>The first run ends when that tree is forced</b>: the sort, but only as much merging as the demanded prefix needs."),
], "Timing the array plain sort and the first run with DCG"))
L.append(anchored(listing(LT, lt, dm0, dl1, "fumola", [
    (dm0, dt - 1, "new92", "<b>The demand, said as what it means</b> (Matthew: “what if we use a symbolic encoding of the demand?”, then “just have: #one #all #fraction #count”): the first chunk, all of it, a fraction of the chunks, or a number of chunks; never a count of elements."),
    (dt, dt, "new92", "The four demands a program can make."),
    (dl0, dlf - 1, "new92", "<b>The stopping rule is a level</b> (Matthew: “a ‘canonical’ stopping criteria that isn’t sensitive to the outer demand’s actual number”): the tree stops before the first chunk whose symbol is above level L. Where it stops depends only on the chunks’ own symbols."),
    (dlf, dl1, "new92", "The number only picks L, rounded up to a power of two: about 2<sup>L − K + 1</sup> chunks come before the first above L, so every count in one band gets the same L, and so the same tree and the same memo entries. <code>#one</code> and <code>#all</code> need no level."),
], "New: the demand, and its level"), "demand"))
L.append(anchored(listing(LT, lt, dd0, dv1, "fumola", [
    (dd0, dd1, "new92", "<code>#one</code> is the first chunk alone, its next cell not forced, so only the merging that one chunk needs runs; <code>#all</code> is the whole stream’s tree; any other demand is the stream up to its level."),
    (dv0, dvc - 1, "new92", "<b>The prefix at a level</b>: no code of its own beyond the first chunk."),
    (dvc, dv1, "new92", "<b>The whole stream’s own recursion</b> (<code>chunkTreeRec</code>, next), with its top bounded by L instead of unbounded: the bound is the parent level the top step compares against, so it stops exactly where the whole tree’s top would turn above L."),
], "New: building the demanded tree"), "demanded-tree"))
L.append(anchored(listing(LT, lt, ot0, ot1, "fumola", [
    (ot0, orr - 1, "same", "Report 87’s output tree over the whole stream: <code>#all</code> calls this."),
    (orr, olv - 1, "", "One step: a cell of the sorted stream, the tree so far on its left, and the level of the node it would join."),
    (olv, olv, "new92", "<b>Where every prefix stops</b>: a chunk above the parent’s level ends this step. With the top bounded by L, the same test ends the demanded prefix, so a prefix always ends on a level boundary, the same one for every demand that picks L."),
    (o1t, o1t, "new92", "The right side, a thunk named by the chunk’s symbol, its arguments the stream cell, the leaf and the chunk’s own level: <b>nothing counts</b>, so after an edit its memo key is the same unless the cell itself changed."),
    (o2t, ot1, "new92", "The rest at the parent’s level. <b>The levels nest</b>: the prefix at L + 1 holds the prefix at L, and every step inside it is the same named thunk, so a larger demand reuses a smaller one’s work; only the top spine differs."),
], "The whole stream’s tree, which every demand now uses"), "whole-tree"))
L.append(anchored(listing(LT, lt, up0, up1, "fumola", [
    (up0, up0 + 7, "", "<b>Replaced: the prefix tree by a count of elements</b>, what this report first measured, kept in the library for comparison."),
    (ur1, ur2, "", "The count still wanted, passed from step to step. <b>The challenge</b>: a removal shrinks one chunk by one element, so every later step is handed a different count, misses its memo, and runs again: the whole demanded prefix re-walked after each edit, and at d = all the whole output."),
    (ur2 + 1, up1, "", "Its thunks named apart (<code>prec1</code>, <code>pbinary</code>, <code>prec2</code>) from the whole tree’s."),
], "Replaced: the prefix by a count of elements, and why"), "counted-prefix"))
L.append(listing(LT, lt, bs0, br1, "fumola", [
    (bs0, bs1, "", "The sort’s entry, a named thunk over the list of chunks."),
    (br0, br1, "", "<b>The balanced cut</b>: each run of chunks cut at the highest gap in its middle third, each side a thunk named by the cut, the merge within the cut’s space. Both sides are forced, but a side’s result is a stream whose first chunk only is made."),
], "The sort over chunks, balanced"))
L.append(listing(LT, lt, lf0, lf1, "fumola", [
    (lf0, lf1, "", "A leaf: one chunk sorted in Fumola by <code>le</code>, a thunk named by its chunk. Every leaf is sorted on a first run, at any demand: a merge needs both sides’ first elements."),
], "A leaf chunk"))
L.append(listing(LT, lt, cm0, cm1, "fumola", [
    (cm0, cut - 1, "", "The merge of two chunk streams by <code>le</code>, an element at a time."),
    (cut, cut + 6, "", "<b>The cut that makes demand matter.</b> When the next element starts a chunk, the chunk so far goes out and the rest of the merge becomes a named thunk. Until someone forces it, the rest of this merge does not run."),
    (cut + 7, cm1, "", "Otherwise push and recur."),
], "The lazy merge, a chunk at a time"))
L.append(generated(BENCH, o0, o1, [
    (o0, o0 + 3, "", "Each removal inside <code>A.scratch</code>, which puts the DCG back afterwards: every repair starts from the same first run."),
    (rm - 1, rm, "timed", "The edit: one element removed from its chunk."),
    (tn, tr, "timed", "<b>The repair: <code>OutTree</code> forced again</b>, the demand re-made by the DCG, not by the harness walking the stream."),
    (tr + 1, t1, "new92", "The prefix read out after the clock, to check it; with a demand set, the end time is the repair’s."),
    (t1 + 1, o1, "", "Printed: the time, the DCG’s counts, the check."),
], "One removal and its repair (timed as “a repair”)"))
L.append(listing(SWP, swp, sd0, sd1, "python", [
    (sd0, sd1, "new92", "The generator’s demand: <code>FRAC=one|all|frac:F|count:N</code> names it as an <code>M.Demand</code> and swaps the output tree for <code>chunkStreamTreeDemand</code>, turning off every walk of the whole output. (<code>DEMAND=d</code>, the element count, stays for comparison.)"),
], "The bench generator’s demand switch"))

# ---- the tree plain sort: the DCG sort's algorithm, balanced, with no thunks and no cells (in every run)
tp0 = at(BENCH, r"we are never measuring any sort"); tp1 = at(BENCH, r"func plainTreeSort\("); tt0s = at(BENCH, r"let ts0 = clock"); tt1s = at(BENCH, r"let ts1 = clock")
L.append(generated(BENCH, tp0, tt1s, [
    (tp0, tp0 + 4, "new92", "<b>The tree plain sort</b> (Matthew: “the same algorithm, but no thunks and no get on cells”): the DCG sort’s own algorithm, <code>balancedChunkRun</code> above, over an array of the same chunks."),
    (tp0 + 5, at(BENCH, r"func plainBalancedRun\(") - 1, "new92", "Where to cut a run of chunks: as <code>balancedCut</code> cuts it, the highest symbol level among positions n/3 to n − n/3, ties to the later."),
    (at(BENCH, r"func plainBalancedRun\("), tp1, "new92", "The run: a leaf chunk sorted by <code>le</code>; else cut, each side sorted, the two merged by <code>le</code> (ties the left). Eager arrays, no thunks, no cells."),
    (tt0s, tt1s, "timed", "Timed alone, from scratch, in every run: the “tree plain sort” of figures 2 and 3 and tables 2 and 3."),
], "The tree plain sort: the DCG sort’s algorithm without the graph"))
# ---- section 2.4: the minimum element (MIN=1), and the plain ways to find it
mn0 = at(MINP, r"func scanMin\("); mn1 = at(MINP, r"let minOf2 = ")
pm0 = at(MINP, r"func plainMin\("); pm1 = at(MINP, r"let tq1 = clock")
tm0 = at(MINP, r"// \(Matthew, 2026-12-12: \"plain min"); tm1 = at(MINP, r"let tt1 = clock")
mb0 = at(MINP, r"let tb0 = clock"); mo = at(MINP, r"let outTree_ = "); mb1 = at(MINP, r"let tb1 = clock")
ru0, ru1 = block(lt, r"public func reduceUp<X,Y>\(")
L.append(generated(MINP, pm0, tm1, [
    (pm0, pm0, "", "<b>The plain scan</b>: one pass left to right over an array, the minimum so far carried along. A fair way to find the minimum element once, but an array is not incremental: nothing of it carries over to the next edit."),
    (pm0 + 1, pm1, "timed", "Timed alone, from scratch: the “plain scan” of section 2.4."),
    (tm0, at(MINP, r"func plainReduce\(") - 1, "new92", "<b>The plain tree reduction</b> (Matthew: “we should use reduceUp over a levelTree”): the same chunks, a <b>pure level tree</b> over them (<code>pureLevelTree</code>’s type, no cells) built by <code>fromList</code>’s rule, a chunk’s symbol’s level against its parent’s."),
    (at(MINP, r"func plainReduce\("), tm1 - 3, "new92", "Reduced bottom-up by plain recursion, <code>reduceUp</code>’s program with <b>no thunks</b>: a leaf’s minimum by <code>chunkMin</code>, a node’s by <code>minOf2</code>, the same two functions the DCG uses."),
    (tm1 - 2, tm1, "timed", "Timed alone, from scratch: chunking, the pure tree and its reduction; checked equal to the scan’s answer."),
], "The plain ways to find the minimum element (section 3.4)", "data/bench-min-k8.fumola", "with <code>MIN=1</code>, K = 8"))
L.append(generated(MINP, mn0, mn1, [
    (mn0, mn0 + 3, "new92", "A leaf chunk’s minimum, by a scan of the chunk (its (symbol, element) pairs)."),
    (mn1 - 1, mn1 - 1, "new92", "<code>chunkMin</code>: the minimum of a leaf, for <code>reduceUp</code>."),
    (mn1, mn1, "new92", "<code>minOf2</code>: a node’s minimum, the lesser of its two sides (the left on a tie)."),
], "The minimum element by reduceUp: a leaf’s, and a node’s (section 3.4)", "data/bench-min-k8.fumola", "with <code>MIN=1</code>, K = 8"))
L.append(generated(MINP, mb0, mb1, [
    (mb0, mo - 1, "timed", "The first run starts as the sort’s does: the input cut into chunks, a list, the level tree over it (the tree the sort divides)."),
    (mo, mo, "new92", "<b>The minimum element as the output</b>: <code>reduceUp</code> over that same tree, in the named thunk <code>OutTree</code>; the sort is defined but never forced."),
    (mo + 1, mb1, "timed", "The first run ends when that thunk is forced; each repair forces it again after a removal."),
], "The minimum element’s first run (section 3.4)", "data/bench-min-k8.fumola", "with <code>MIN=1</code>, K = 8"))
L.append(listing(LT, lt, ru0, ru1, "fumola", [
    (ru0, ru1, "same", "<b>reduceUp</b>, the level tree’s own reduction, unchanged: a leaf by <code>element</code>, a node by <code>binary</code> of its two sides, each node a thunk named by its symbol, so after an edit only the nodes over it run again."),
], "reduceUp, from levelTree.fumola"))
# ---- section 2.5: memory over a series of kept edits (COMPOUND=1)
kp0 = at(MEMD, r"// \(COMPOUND=1"); kp1 = at(MEMD, r"debug_show\(\(tr - t0, A.Native.size")
L.append(generated(MEMD, kp0, kp1 + 1, [
    (kp0, kp0 + 1, "new92", "<b>Each removal kept</b>: no <code>A.scratch</code>, so each repair starts from the last one, and the graph’s memory is what a long run leaves."),
    (kp0 + 2, kp1 - 1, "timed", "The removal and the demand forced again, timed."),
    (kp1, kp1 + 1, "new92", "Recorded after each edit: the time, the graph’s nodes, and the process’s resident memory (<code>prim \"rssKb\"</code>, below)."),
], "A DCG approach over a series of kept edits (section 3.5)", "data/bench-mem-k8-frac0.25.fumola", "with <code>COMPOUND=1 FRAC=frac:0.25</code>, K = 8"))
ag0 = at(MEMP, r"func again\("); ag1 = at(MEMP, r"let cur = cur0"); ap0 = at(MEMP, r"let \(cur, (curv, )?last, note\) = again")
rm0 = at(MEMP, r"func indexOf\(")
L.append(generated(MEMP, rm0, ap0 + 1, [
    (rm0, ag0 - 1, "new92", "<b>A removal by position</b> on the arrays (im_rc Vectors): the element’s index found by a scan that builds nothing, then two splits and a concat, each sharing the rest of the array with the version before."),
    (ag0, ag1, "new92", "<b>The array plain sort’s arm</b>: after each kept removal, the whole input sorted again from scratch, its latest result kept as a live program would show it; the time and the resident memory after each."),
    (ap0, ap0 + 1, "", "One edit, and its numbers onto the output."),
], "The array plain sort over a series of kept edits (section 3.5)", "data/bench-mem-plain.fumola", "with <code>COMPOUND=1 ARM=plain</code>"))
rk0, rk1 = block(vp, r"pub fn rss_kb\(")
L.append(listing(VP, vp, rk0 - 1, rk1, "rust", [
    (rk0 - 1, rk1, "new92", "<b>The new primitive</b> <code>rssKb</code>: the process’s resident memory now, read from <code>/proc/self/statm</code>, for benches that follow their own memory edit by edit."),
], "prim \"rssKb\", in Fumola’s runtime (section 3.5)"))

TITLE = "Report 92: the code measured"
CSS = style.BASE
PAGE_CSS = style.PAGE_CSS
PAGE_CSS += """
  .seg.new92 { border-left-color: #9b59d0; } .chip.new92 { border-color: #9b59d0; }
  span.ln { font-variant-numeric: tabular-nums; color: var(--muted); }
"""
body = f"""<body><main>
<p><a href="./">← This machine’s figures</a> · <a href="https://matthewhammer.org/hazel/reports/092/">Hazel report 92</a></p>
<h1>{TITLE}</h1>
<p class="sub">The Fumola code that <code>tools/report92/run.py</code> measured, at <a href="https://github.com/Adapton/fumola/tree/{COMMIT}"><code>{COMMIT[:10]}</code></a>, with notes in the margin from report 92.</p>
<p>Two sorts run on the same 50,000 elements. <b>The array plain sort</b> is a merge sort with no graph: after an edit it sorts everything again. <b>The sort with DCG</b> is the chunked merge sort of reports 87 and 88, divided by the balanced cut, whose merges make their output a chunk at a time, lazily. New here, the output is <b>demanded</b> through a level tree built from that lazy stream, <b>up to a level</b> that the demand picks (<code>#one</code>, <code>#all</code>, <code>#fraction</code>, <code>#count</code>): the first run ends when that tree is forced, and so does each repair, so only the merging the demanded prefix needs ever runs. Where the prefix stops depends only on the chunks’ symbols, never on a count, so a repair reruns only the steps near the edit (this page’s section 1). Then (section 3.4) the minimum element found directly by <code>reduceUp</code> over the same tree, against three plain baselines: the sort, a <b>scan</b> (one pass over the array) and a <b>recursion</b> over halves with no thunks; and (section 3.5) every approach over a series of edits, each kept, with its memory.</p>
<p class="legend">In the margin: <span><span class="chip same">as in the array plain sort</span></span><span><span class="chip new92">new in report 92</span></span><span><span class="chip timed">the clock</span></span></p>
{"".join(L)}
<p class="note">Made by <code>tools/report92/code.py</code>; each listing from levelTree.fumola and the generator is cut with <code>git show</code> at the commit above, and the bench program is the generator’s output, <a href="data/bench-k12-frac0.25.fumola">kept here</a>.</p>
</main></body></html>
"""
head = ("<!doctype html>\n<html lang=\"en\"><head><meta charset=\"utf-8\">\n<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
        f"<title>{TITLE}</title>\n<meta name=\"description\" content=\"The code report 92 times: the array plain sort, the chunked sort with DCG, and the output demanded as a level tree up to a level the demand picks, with margin notes.\">\n"
        "<style>" + CSS + EXTRA + PAGE_CSS + "</style>\n</head>\n")
open(os.path.join(HERE, "code.html"), "w", encoding="utf-8").write(head + body)
print("wrote", os.path.join(HERE, "code.html") + ":", len(L), "listings at", COMMIT[:10])
