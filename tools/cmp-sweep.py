import sys, random, os
# ^ticket(1008), ^report(88): tools/chunk-time-sweep.py's bench, sorting by a comparator written in Fumola (CMP=nat,
# record, point, seq16 or seq128: mergeSort.fumola's natLe, recordLe, pointLe, seqLe), so the merge function's cost is
# an axis. The plain merge sort and the chunked sort with DCG (Seq.chunkTreeSortBy_) both take the comparator; "native"
# is 0 (Rust's arraySort orders built-in values only: Rust's sort by the same comparator is rust_sort_probe's
# RUST_SORT_KIND, timed beside this). Each output is checked sorted under the comparator, with the right count (ties
# may come out in another order than the plain sort's).
#   CMP=record STICKY=12 python3 tools/cmp-sweep.py inductive <size> <K> <count | at:p,q,...>
naming, size, k, count = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]), sys.argv[4]
rng = random.Random(7)
positions = [int(p) for p in count[3:].split(",")] if count.startswith("at:") else sorted(rng.sample(range(1, size), int(count)))
KIND = os.environ.get("CMP", "nat")
MK, LE, TY = {"nat": ("natOf", "natLe", "Nat"), "record": ("recordOf", "recordLe", "(Nat, Nat, Nat)"), "point": ("pointOf", "pointLe", "(Nat, Nat)"),
              "seq16": ("seq16Of", "seqLe", "[Nat]"), "seq128": ("seq128Of", "seqLe", "[Nat]")}[KIND]
STICKY = os.environ.get("STICKY")
# SHAPE=balanced: the chunks divided by the balanced cut (Seq.balancedChunkSortBy_), not by the level tree's shape
SHAPE = os.environ.get("SHAPE", "tree")
SORT = "M.balancedChunkSortBy_(head, k, le)" if SHAPE == "balanced" else "M.chunkTreeSortBy_(force tree_, k, le)"
sticky = f"  M.setStickyLevel({int(STICKY)});\n" if STICKY else ""
# (^ticket(1017), ^report(92)) DEMAND=d: the output is a level tree over the sorted stream's first d elements only
# (M.chunkStreamTreeUpTo), held in the named thunk `OutTree; the first run and each repair end at that thunk forced. No
# walk of the whole output anywhere (it would force every merge): the checks read the prefix tree, after the clocks.
DEMAND = os.environ.get("DEMAND")
OUT_TREE = f"M.chunkStreamTreeUpTo(force (force sorted_), {int(DEMAND)})" if DEMAND else "M.chunkStreamTree(force (force sorted_))"
# (Matthew, 12-12: "use a chunk count ... or better still ---- chunk count fraction"; "what if we use a symbolic encoding
# of the demand?") FRAC names the demand, M.Demand: all, one, count:N (chunks), frac:F (of the input's
# chunks); M.chunkStreamTreeDemand builds the tree over it, all with no count, the rest counted in chunks. Replaces
# DEMAND (an element count, which made the tree's build re-walk the demanded prefix after each edit)
FRAC = os.environ.get("FRAC")
LAZY_RUN = "let tz0 = 0; let tz1 = 0; let lazyOut = [];"
if FRAC:
    DEMAND_SYM = {"all": "#all", "one": "#one"}.get(FRAC) or (
        "#count(" + FRAC.split(":")[1] + ")" if FRAC.startswith("count:") else
        "#fraction(" + FRAC.split(":")[1] + ")" if FRAC.startswith("frac:") else None)
    assert DEMAND_SYM, ("FRAC is all, one, count:N or frac:F", FRAC)
    # (Matthew, 12-12: "yes, do this level-based stopping approach") the tree stops at the first chunk above a level, set
    # from the demand: printed are that level (dlevel; none for one and all) and how many elements the tree holds
    DEMAND_CHUNKS = f"(switch (M.demandLevel({DEMAND_SYM}, chunks.size(), k)) {{ case (?l) l; case null 0 }})"
    OUT_TREE = f"M.chunkStreamTreeDemand(force (force sorted_), {DEMAND_SYM}, chunks.size(), k)"
    LAZY_RUN = (f"let tz0 = clock(); let lazyChunks = M.chunkInput(array, k); let lazyOut = lazyTake(lazyRun(lazyChunks, 0, lazyChunks.size()), true, {'true' if FRAC == 'one' else 'false'}, "
                f"(switch (M.demandLevel({DEMAND_SYM}, lazyChunks.size(), k)) {{ case (?l) ?((l + 1) * 262144 - 1); case null null }}), []); let tz1 = clock();")
    DEMAND = "1"  # (the checks below: a sorted prefix, equal to the plain sort's, at least one element)
# (^ticket(1017), ^report(92); Matthew, 2026-12-12: "use reduceUp to find the min in the same levelTree that we are sorting")
# MIN=1: the output is the least element, by M.reduceUp over the input's level tree of chunks (the tree the sort's
# divisions come from): a leaf chunk's least by a scan, a node's the lesser of its sides (ties the left), each node a
# named thunk in a space of its own. The first run and each repair end at that thunk forced. Beside it, timed in every
# run: the plain merge sort from scratch, as always, and a plain scan for the least from scratch ("pmin").
MIN = bool(os.environ.get("MIN"))
if MIN: OUT_TREE = "M.reduceUp(@((force tree_)!), null, chunkMin, minOf2)"
COMPOUND = bool(os.environ.get("COMPOUND"))
# (SIZES=1 or SIZES=bytes, ^ticket(1020)) after each kept removal, each component of the Core and the graph (prim
# "coreSizes": name, entries, and with SIZES=bytes its JSON bytes); interpreted only
SIZES = os.environ.get("SIZES")
SIZES_TAIL = (' # " sizes " # debug_show(prim "coreSizes" (' + ("true" if SIZES == "bytes" else "false") + '))') if SIZES else ""
# (^ticket(1048), CHECK=1 with COMPOUND=1) each kept removal is handed the removals so far, and its result checked
# against the sort of what remains: a correctness run of the memory sweep's own sequence, apart from its measurement
CHECK = bool(os.environ.get("CHECK"))
# (the removals so far are the first i + 1 of one array, written once: kept removals come in ascending order)
if COMPOUND and CHECK: assert positions == sorted(positions), "CHECK=1 wants the kept removals in ascending order"
REM_ALL = ("  let remAll : [Nat] = [" + ", ".join(map(str, positions)) + "];\n") if COMPOUND and CHECK else ""
removals = "".join(f'  let out = out # " " # debug_show({p}) # ":" # {"kept" if COMPOUND else "one"}({p}{", " + str(i + 1) if COMPOUND and CHECK else ""});\n' for i, p in enumerate(positions))
# (COMPOUND=1 ARM=plain, ^report(92)'s memory) the plain arm: the same input and removals, each kept; after each, the
# whole input sorted again by the plain merge sort, its result kept as a live program would show it; the time and the
# process's resident memory after each
if os.environ.get("ARM") == "plain":
    rem = "".join(f'  let (cur, curv, last, note) = again(cur, curv, {p});\n  let out = out # " " # debug_show({p}) # ":" # note;\n' for p in positions)
    print(f'''import M "fumola/collections/levelTree";
import R "fumola/collections/randomInput";
import MS "fumola/examples/mergeSort/mergeSort";
do {{
  let mk = MS.{MK}; let le = MS.{LE};
  func keyed(a : [(Symbol, Nat)], i : Nat, acc : [(Symbol, {TY})]) : [(Symbol, {TY})] {{ if (i >= a.size()) acc else keyed(a, i + 1, prim "arrayPushBack" (acc, (a[i].0, mk(a[i].1)))) }};
  func vals(a : [(Symbol, {TY})], i : Nat, acc : [{TY}]) : [{TY}] {{ if (i >= a.size()) acc else vals(a, i + 1, prim "arrayPushBack" (acc, a[i].1)) }};
  func without(a : [(Symbol, {TY})], s : Symbol, i : Nat, acc : [(Symbol, {TY})]) : [(Symbol, {TY})] {{ if (i >= a.size()) acc else if (a[i].0 == s) without(a, s, i + 1, acc) else without(a, s, i + 1, prim "arrayPushBack" (acc, a[i])) }};
  func mergeInto(l : [{TY}], r : [{TY}], i : Nat, j : Nat, acc : [{TY}]) : [{TY}] {{
    if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
    else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
    else if (le(l[i], r[j])) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
    else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
  }};
  func plainSort(a : [{TY}]) : [{TY}] {{
    if (a.size() <= 1) a else {{ let (l, r) = prim "arraySplitAt" (a, a.size() / 2); mergeInto(plainSort(l), plainSort(r), 0, 0, []) }}
  }};
  let clock = func() : Nat {{ prim "clockMicros" () }};
  let raw = R.generateRandomInput(10, {size});
  let cur0 = keyed(raw, 0, []);
  let tp0 = clock();
  let first = plainSort(vals(cur0, 0, []));
  let tp1 = clock();
  // (Matthew, 12-12: "how do we do the removals? Are we using the im_rc Vector structure?") a removal by position on
  // the arrays (im_rc Vectors): the element's index found by a scan that builds nothing, then two splits and a concat,
  // each sharing the rest of the array with the version before; the keyed input and its values side by side
  func indexOf(a : [(Symbol, {TY})], s : Symbol, i : Nat) : Nat {{ if (i >= a.size() or a[i].0 == s) i else indexOf(a, s, i + 1) }};
  func dropAtK(a : [(Symbol, {TY})], i : Nat) : [(Symbol, {TY})] {{ if (i >= a.size()) a else {{ let (l, r) = prim "arraySplitAt" (a, i); let (_, r2) = prim "arraySplitAt" (r, 1); prim "arrayConcat" (l, r2) }} }};
  func dropAtV(a : [{TY}], i : Nat) : [{TY}] {{ if (i >= a.size()) a else {{ let (l, r) = prim "arraySplitAt" (a, i); let (_, r2) = prim "arraySplitAt" (r, 1); prim "arrayConcat" (l, r2) }} }};
  func again(cur : [(Symbol, {TY})], curv : [{TY}], p : Nat) : ([(Symbol, {TY})], [{TY}], [{TY}], Text) {{
    let t0 = clock();
    let i = indexOf(cur, raw[p].0, 0);
    let c2 = dropAtK(cur, i); let v2 = dropAtV(curv, i);
    let sorted = plainSort(v2);
    let t1 = clock();
    (c2, v2, sorted, debug_show((t1 - t0, sorted.size(), prim "rssKb" ())))
  }};
  let cur = cur0; let curv = vals(cur0, 0, []); let last = first;
  let out = "chunks 0 cells 0 nodes 0 plain " # debug_show(tp1 - tp0) # " native 0 build 0 rss0 " # debug_show(prim "rssKb" ()) # " kept";
{rem}  out
}}''')
    sys.exit(0)
print(f'''import A "fumola/system/adapton";
import M "fumola/collections/levelTree";
import P "fumola/collections/pureLevelTree";
import List "fumola/collections/List";
import R "fumola/collections/randomInput";
import MS "fumola/examples/mergeSort/mergeSort";
do {{
  let mk = MS.{MK}; let le = MS.{LE};
  type LazyCell = {{ chunk : [({TY}, Symbol)]; next : () -> ?LazyCell }};
  func elems(a : [(Symbol, Nat)], i : Nat, acc : [{TY}]) : [{TY}] {{ if (i >= a.size()) acc else elems(a, i + 1, prim "arrayPushBack" (acc, mk(a[i].1))) }};
  func keyed(a : [(Symbol, Nat)], i : Nat, acc : [(Symbol, {TY})]) : [(Symbol, {TY})] {{ if (i >= a.size()) acc else keyed(a, i + 1, prim "arrayPushBack" (acc, (a[i].0, mk(a[i].1)))) }};
  func mergeInto(l : [{TY}], r : [{TY}], i : Nat, j : Nat, acc : [{TY}]) : [{TY}] {{
    if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
    else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
    else if (le(l[i], r[j])) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
    else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
  }};
  func plainSort(a : [{TY}]) : [{TY}] {{
    if (a.size() <= 1) a else {{ let (l, r) = prim "arraySplitAt" (a, a.size() / 2); mergeInto(plainSort(l), plainSort(r), 0, 0, []) }}
  }};
  func sortedUnder(a : [{TY}], i : Nat) : Bool {{ if (i + 1 >= a.size()) true else if (le(a[i], a[i + 1])) sortedUnder(a, i + 1) else false }};
  let count = func(c : Symbol) : Nat {{ @(`adapton(`counts)(c)) }};
  let peekN = func(c : Symbol) : Nat {{ switch (A.peek(c)) {{ case (?n) n; case _ 0 }} }};
  A.reset();
{sticky}{REM_ALL}  let size = {size}; let k = {k};
  let clock = func() : Nat {{ prim "clockMicros" () }};
  let raw = R.generateRandomInput(10, size);
  let array = keyed(M.stickyInput(raw), 0, []);
  func highest(i : Nat, best : Nat, bestLevel : Nat) : Nat {{
    if (i >= size) best
    else {{ let l = prim "symbolLevel" (raw[i].0); if (l > bestLevel) highest(i + 1, i, l) else highest(i + 1, best, bestLevel) }}
  }};
  let rootAt = highest(1, 1, 0);
  let rawVals = elems(raw, 0, []);
  func scanMin(c : [(Symbol, {TY})], i : Nat, best : ?{TY}) : ?{TY} {{
    if (i >= c.size()) best
    else switch best {{ case null scanMin(c, i + 1, ?(c[i].1)); case (?b) if (le(b, c[i].1)) scanMin(c, i + 1, best) else scanMin(c, i + 1, ?(c[i].1)) }}
  }};
  let chunkMin = func(s : Symbol, c : [(Symbol, {TY})]) : ?{TY} {{ scanMin(c, 0, null) }};
  let minOf2 = func(s : Symbol, a : ?{TY}, b : ?{TY}) : ?{TY} {{ switch (a, b) {{ case (null, _) b; case (_, null) a; case (?x, ?y) if (le(x, y)) a else b }} }};
  func plainMin(a : [{TY}], i : Nat, best : {TY}) : {TY} {{ if (i >= a.size()) best else if (le(best, a[i])) plainMin(a, i + 1, best) else plainMin(a, i + 1, a[i]) }};
  let tq0 = clock();
  let pm = plainMin(rawVals, 1, rawVals[0]);
  let tq1 = clock();
  // (Matthew, 2026-12-12: "plain min, which does a direct bottom up recursion with no thunks"; "we should use reduceUp
  // over a levelTree") the same program with no graph: the input cut into the same chunks, a pure level tree over them
  // built by fromList's rule (a chunk's symbol's level against its parent's), no cells, no thunks; then reduceUp's
  // recursion by plain calls, a leaf's least by chunkMin and a node's by minOf2
  func levelLte(level : Nat, parentLevel : ?Nat) : Bool {{ switch parentLevel {{ case null true; case (?q) level <= q }} }};
  func pureRec(cs : [(Symbol, [(Symbol, {TY})])], i : Nat, left : P.LevelTree<[(Symbol, {TY})]>, parentLevel : ?Nat) : (P.LevelTree<[(Symbol, {TY})]>, Nat) {{
    if (i >= cs.size()) (left, i) else {{
      let symbol = cs[i].0;
      let level = prim "symbolLevel" symbol;
      if (levelLte(level, parentLevel)) {{
        let (right, next) = pureRec(cs, i + 1, #element {{ symbol; element = cs[i].1 }}, ?level);
        pureRec(cs, next, #binary {{ symbol; level; left; right }}, parentLevel)
      }} else (left, i)
    }}
  }};
  func pureTree(cs : [(Symbol, [(Symbol, {TY})])]) : P.LevelTree<[(Symbol, {TY})]> {{
    if (cs.size() == 0) #empty else pureRec(cs, 1, #element {{ symbol = cs[0].0; element = cs[0].1 }}, null).0
  }};
  func plainReduce(t : P.LevelTree<[(Symbol, {TY})]>) : ?{TY} {{
    switch t {{ case (#empty) null; case (#element(e)) chunkMin(e.symbol, e.element); case (#binary(b)) minOf2(b.symbol, plainReduce(b.left), plainReduce(b.right)) }}
  }};
  func treeMin(a : [(Symbol, {TY})]) : {TY} {{ switch (plainReduce(pureTree(M.chunkInput(a, k)))) {{ case (?v) v; case null a[0].1 }} }};
  let tt0 = clock();
  let ptm = treeMin(array);
  let tt1 = clock();
  // (Matthew, 2026-12-12: "we are never measuring any sort over the input level tree --- a plain one that is eager"; "let's
  // have the plain version also balance, if we are balancing in the DCG version"; "the same algorithm, but no thunks and
  // no get on cells") the DCG sort's algorithm (levelTree's balancedChunkRun) over an array of the same chunks: a run of
  // chunks cut where balancedCut cuts it (the highest symbol level among positions n/3 to n - n/3, ties to the later), a
  // leaf chunk sorted by le (sortByLe's merge sort), the two sides merged by le (ties the left); no thunks, no cells
  func chunkVals(c : [(Symbol, {TY})], i : Nat, acc : [{TY}]) : [{TY}] {{ if (i >= c.size()) acc else chunkVals(c, i + 1, prim "arrayPushBack" (acc, c[i].1)) }};
  func cutAt(cs : [(Symbol, [(Symbol, {TY})])], start : Nat, i : Nat, lo : Nat, hi : Nat, best : Nat, bestLevel : Nat, found : Bool) : Nat {{
    if (i > hi) (if found best else lo) else {{
      let l = prim "symbolLevel" (cs[start + i].0);
      if (i >= lo and (not found or l >= bestLevel)) cutAt(cs, start, i + 1, lo, hi, i, l, true) else cutAt(cs, start, i + 1, lo, hi, best, bestLevel, found)
    }}
  }};
  func plainBalancedRun(cs : [(Symbol, [(Symbol, {TY})])], start : Nat, n : Nat) : [{TY}] {{
    if (n == 0) [] else if (n <= 1) plainSort(chunkVals(cs[start].1, 0, [])) else {{
      let t = n / 3;
      let lo = if (t < 1) 1 else t;
      let hi = if (t < 1) n - 1 else n - t;
      let best = cutAt(cs, start, 1, lo, hi, lo, 0, false);
      mergeInto(plainBalancedRun(cs, start, best), plainBalancedRun(cs, start + best, n - best), 0, 0, [])
    }}
  }};
  func plainTreeSort(cs : [(Symbol, [(Symbol, {TY})])]) : [{TY}] {{ plainBalancedRun(cs, 0, cs.size()) }};
  let ts0 = clock();
  let pts = plainTreeSort(M.chunkInput(array, k));
  let ts1 = clock();
  // (^ticket(1034), Astra's 2 x 2: demand-driven, from scratch) the lazy plain sort: the DCG sort's algorithm (the same
  // chunks, the same balanced cut, each leaf sorted as the run is built, each merge's rest a closure run when the consumer
  // reaches it, at most once), no thunks and no cells; it stops where the demanded tree stops: after the first chunk (#one),
  // before the first chunk past the first whose name is above the demand's level, or at the end (#all)
  func mergeIntoP(l : [({TY}, Symbol)], r : [({TY}, Symbol)], i : Nat, j : Nat, acc : [({TY}, Symbol)]) : [({TY}, Symbol)] {{
    if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
    else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
    else if (le(l[i].0, r[j].0)) mergeIntoP(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
    else mergeIntoP(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
  }};
  func plainSortP(a : [({TY}, Symbol)]) : [({TY}, Symbol)] {{
    if (a.size() <= 1) a else {{ let (l, r) = prim "arraySplitAt" (a, a.size() / 2); mergeIntoP(plainSortP(l), plainSortP(r), 0, 0, []) }}
  }};
  func swapPairs(c : [(Symbol, {TY})], i : Nat, acc : [({TY}, Symbol)]) : [({TY}, Symbol)] {{ if (i >= c.size()) acc else swapPairs(c, i + 1, prim "arrayPushBack" (acc, (c[i].1, c[i].0))) }};
  let lazyNil = func() : ?LazyCell {{ null }};
  func lazyAdvance(c : LazyCell, i : Nat) : (?LazyCell, Nat) {{ if (i + 1 < c.chunk.size()) (?c, i + 1) else (c.next(), 0) }};
  func lazyMerge(xc : ?LazyCell, i : Nat, yc : ?LazyCell, j : Nat, acc : [({TY}, Symbol)]) : ?LazyCell {{
    switch (xc, yc) {{
      case (null, null) {{ if (acc.size() == 0) null else ?{{ chunk = acc; next = lazyNil }} }};
      case _ {{
        let takeX = switch (xc, yc) {{ case (?_, null) true; case (null, ?_) false; case (?x, ?y) le(x.chunk[i].0, y.chunk[j].0); case _ true }};
        let e = if takeX (xc!).chunk[i] else (yc!).chunk[j];
        if (acc.size() > 0 and prim "symbolLevel" (e.1) >= k * 262144) ?{{ chunk = acc; next = func() : ?LazyCell {{ lazyMerge(xc, i, yc, j, []) }} }}
        else if takeX {{ let (x2, i2) = lazyAdvance(xc!, i); lazyMerge(x2, i2, yc, j, prim "arrayPushBack" (acc, e)) }}
        else {{ let (y2, j2) = lazyAdvance(yc!, j); lazyMerge(xc, i, y2, j2, prim "arrayPushBack" (acc, e)) }}
      }};
    }}
  }};
  func lazyRun(cs : [(Symbol, [(Symbol, {TY})])], start : Nat, n : Nat) : ?LazyCell {{
    if (n == 0) null
    else if (n <= 1) {{ let leaf = cs[start].1; if (leaf.size() == 0) null else ?{{ chunk = plainSortP(swapPairs(leaf, 0, [])); next = lazyNil }} }}
    else {{
      let t = n / 3;
      let lo = if (t < 1) 1 else t;
      let hi = if (t < 1) n - 1 else n - t;
      let best = cutAt(cs, start, 1, lo, hi, lo, 0, false);
      lazyMerge(lazyRun(cs, start, best), 0, lazyRun(cs, start + best, n - best), 0, [])
    }}
  }};
  func chunkValsP(c : [({TY}, Symbol)], i : Nat, acc : [{TY}]) : [{TY}] {{ if (i >= c.size()) acc else chunkValsP(c, i + 1, prim "arrayPushBack" (acc, c[i].0)) }};
  func lazyTake(c : ?LazyCell, first : Bool, one : Bool, bound : ?Nat, acc : [{TY}]) : [{TY}] {{
    switch c {{
      case null acc;
      case (?cell) {{
        let stop = (not first) and (one or (switch bound {{ case (?b) prim "symbolLevel" (cell.chunk[0].1) > b; case null false }}));
        if stop acc else lazyTake(cell.next(), false, one, bound, chunkValsP(cell.chunk, 0, acc))
      }};
    }}
  }};
  {LAZY_RUN}
  let tp0 = clock();
  let plainSorted = plainSort(rawVals);
  let tp1 = clock();
  let tb0 = clock();
  let chunks = M.chunkInput(array, k);
  {"let demandLevel : Nat = " + DEMAND_CHUNKS + ";" if FRAC else ""}
  let head = do within space `inputList {{ `inputHead := List.fromIter(chunks.vals()) }};
  let tree_ = `LevelTreeFromList := thunk {{ do within space `inputTree {{ M.fromList(@(head)) }} }};
  let sorted_ = `Sorted := thunk {{ do within space `mergeSort {{ {SORT} }} }};
  let output_ = `Output := thunk {{ M.chunkStreamVals(force (force sorted_), []) }};
  let outTree_ = `OutTree := thunk {{ do within space `outputTree {{ {OUT_TREE} }} }};
  let tree0 = force outTree_;
  let tb1 = clock();
  func sameAt(a : [{TY}], b : [{TY}], i : Nat) : Bool {{ if (i >= a.size()) true else if (a[i] == b[i]) sameAt(a, b, i + 1) else false }};
  let out0 = {"(switch tree0 { case (?v) [v]; case null [] })" if MIN else "M.chunkTreeVals(tree0, [])" if DEMAND else "force output_"};
  let want0 = {"1" if MIN else f"(if ({int(DEMAND)} < size) {int(DEMAND)} else size)" if DEMAND else "size"};
  let ok0 = {"out0.size() == 1 and out0[0] == pm and pm == plainSorted[0] and ptm == pm" if MIN else ("out0.size() >= want0" if DEMAND else "out0.size() == size") + " and sortedUnder(out0, 0)"} and plainSorted.size() == size and sortedUnder(plainSorted, 0)
    and pts.size() == size and sortedUnder(pts, 0)
    {"and sameAt(out0, plainSorted, 0)" if DEMAND and not MIN else ""}
    {"and lazyOut.size() == out0.size() and sameAt(lazyOut, out0, 0)" if FRAC and not MIN else ""};
  // (STABLE=1) the output equal to the plain merge sort's, element for element: both stable, so ties in input order
  let built = A.Native.size(A.Native.nodeValsNow());
  let cellsOut = {"0" if DEMAND or MIN else "M.chunkStreamCells(force (force sorted_), 0)"};
  // (^ticket(1048)) a repair's result checked element for element against the sort from scratch of the edited input:
  // the plain sort with one occurrence of the removed value taken out; the demanded prefix must start it (the whole
  // output must equal it), the minimum must be its first
  func dropOne(a : [{TY}], x : {TY}, i : Nat, dropped : Bool, acc : [{TY}]) : [{TY}] {{
    if (i >= a.size()) acc else if ((not dropped) and a[i] == x) dropOne(a, x, i + 1, true, acc) else dropOne(a, x, i + 1, dropped, prim "arrayPushBack" (acc, a[i]))
  }};
  func agrees(got : [{TY}], w : [{TY}]) : Bool {{
    {"got.size() == 1 and w.size() >= 1 and got[0] == w[0]" if MIN else ("got.size() == w.size()" if (not DEMAND or FRAC == "all") else "got.size() >= 1 and got.size() <= w.size()") + " and sameAt(got, w, 0)"}
  }};
  func check(got : [{TY}], p : Nat) : Text {{ if (agrees(got, dropOne(plainSorted, mk(raw[p].1), 0, false, []))) "" else "WRONG" }};
  let one = func(p : Nat) : Text {{
    let s = M.stickySymbol(raw[p].0);
    A.scratch(thunk {{
      let m0 = count(`forceBeginCacheMiss); let r0 = count(`reevaluations); let e0 = peekN(`chunkElements); let g0 = peekN(`chunkMerged);
      let t0 = clock();
      M.chunkRemove(head, s);
      let treeNow = force outTree_;
      let tr = clock();
      let got = {"(switch treeNow { case (?v) [v]; case null [] })" if MIN else "M.chunkTreeVals(treeNow, [])" if DEMAND else "force output_"};
      let t1 = {"tr" if DEMAND or MIN else "clock()"};
      debug_show((t1 - t0, count(`forceBeginCacheMiss) - m0, count(`reevaluations) - r0, peekN(`chunkElements) - e0, peekN(`chunkMerged) - g0, tr - t0))
        # check(got, p)
    }})
  }};
  // (COMPOUND=1, ^report(92)'s memory: each removal kept, one after another, no scratch) a removal and the demand forced
  // again, then the time, the graph's nodes and the process's resident memory (KiB)
  {"func remaining(i : Nat, rem : [Nat], n : Nat, j : Nat, acc : [" + TY + "]) : [" + TY + "] { if (i >= size) acc else if (j < n and rem[j] == i) remaining(i + 1, rem, n, j + 1, acc) else remaining(i + 1, rem, n, j, prim \"arrayPushBack\" (acc, mk(raw[i].1))) };" if CHECK else ""}
  let kept = func(p : Nat{", done : Nat" if CHECK else ""}) : Text {{
    let s = M.stickySymbol(raw[p].0);
    let t0 = clock();
    M.chunkRemove(head, s);
    let now = force outTree_;
    let tr = clock();
    debug_show((tr - t0, A.Native.size(A.Native.nodeValsNow()), prim "rssKb" ())){SIZES_TAIL}
    {("# (if (agrees(" + ("(switch now { case (?v) [v]; case null [] })" if MIN else "M.chunkTreeVals(now, [])" if DEMAND else "force output_") + ", plainSort(remaining(0, remAll, done, 0, [])))) \"\" else \" WRONG\")") if CHECK else ""}
  }};
  let shape = M.treeShape(force tree_);
  let stableNote = {'"stable " # (if (out0.size() == plainSorted.size() and sameAt(out0, plainSorted, 0)) "yes " else "NO ") #' if os.environ.get("STABLE") else '""  #'} "";
  let out = stableNote # {'"dlevel " # debug_show(demandLevel) # " delems " # debug_show(out0.size()) # " " #' if FRAC else ""} "shape " # debug_show(shape.0) # " " # debug_show(shape.1) # " " # debug_show(shape.2) # " chunks " # debug_show(chunks.size()) # " cells " # debug_show(cellsOut) # " nodes " # debug_show(built)
    # " plain " # debug_show(tp1 - tp0) # " pmin " # debug_show(tq1 - tq0) # " ptmin " # debug_show(tt1 - tt0) # " ptsort " # debug_show(ts1 - ts0) # " plazy " # debug_show(tz1 - tz0) # " native 0 build " # debug_show(tb1 - tb0) # (if ok0 "" else " WRONG")
    # " rss0 " # debug_show(prim "rssKb" ()) # {"\" kept\"" if COMPOUND else "\" root \" # debug_show(rootAt) # \":\" # one(rootAt)"};
{removals}  out
}}''')
