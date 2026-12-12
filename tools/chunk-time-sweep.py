import sys, random, os
# ^ticket(1003): tools/chunk-stream-sweep.py with clocks: each step's own time in microseconds (prim "clockMicros"), for the
# chunk-size trade-off in milliseconds. ^report(85), ^ticket(996): chunked input and chunk streams. The input cut into chunks where a symbol's level reaches K
# (levelTree.chunkInput), a List of chunks, a level tree over them (fromList), sorted into a chunk stream
# (levelTree.chunkTreeSort_); then each removal made inside A.scratch by editing one chunk (levelTree.chunkRemove), the
# output forced, its counters read and the output checked; the scratch puts the graph back.
#   python3 tools/chunk-time-sweep.py <inductive|cartesian> <size> <K> <count | at:p,q,...> > /tmp/x.fumola
# The line: chunks, cells, the graph's nodes after the build; "native" the microseconds arraySort takes over the raw values
# (the floor: one sort of an array, no graph), "build" the microseconds of chunking, the tree and the sorted output forced
# from scratch; then for each removal, by its position: (microseconds of the removal and the output forced again, misses,
# reevaluations, elements sorted in chunks, elements merged), OK or WRONG. The check runs after the clock stops.
naming, size, k, count = sys.argv[1], int(sys.argv[2]), int(sys.argv[3]), sys.argv[4]
rng = random.Random(7)
# kinds:B,I (Carroll's question: "a change inside a chunk versus one that crosses a boundary"): B removals of elements that
# start a chunk (removing one joins its chunk to the one before) and I of elements inside a chunk, each evenly spread over
# the input, chosen in the program by the input's own rule; sticky elements (whose placeholder stays) are neither
KINDS = tuple(int(x) for x in count[6:].split(",")) if count.startswith("kinds:") else None
positions = [] if KINDS else ([int(p) for p in count[3:].split(",")] if count.startswith("at:") else sorted(rng.sample(range(1, size), int(count))))
setcell = "  let _ = `lazyMergeSort(`strategy) := #cartesian;\n" if naming == "cartesian" else ""
# STICKY=L: sticky ancestors (^ticket(992)): elements whose symbol's first level sample is L or more keep a placeholder, and a
# removal removes the element's own cell, under its derived symbol
STICKY = os.environ.get("STICKY")
if STICKY: setcell += f"  M.setStickyLevel({int(STICKY)});\n"
print('''import A "fumola/system/adapton";
import M "fumola/collections/levelTree";
import List "fumola/collections/List";
import R "fumola/collections/randomInput";
do {
  func vals(a : [(Symbol, Nat)], i : Nat, acc : [Nat]) : [Nat] { if (i >= a.size()) acc else vals(a, i + 1, prim "arrayPushBack" (acc, a[i].1)) };
  func without(a : [(Symbol, Nat)], s : Symbol, i : Nat, acc : [Nat]) : [Nat] {
    if (i >= a.size()) prim "arraySort" acc else without(a, s, i + 1, if (a[i].0 == s) acc else prim "arrayPushBack" (acc, a[i].1))
  };
  let count = func(c : Symbol) : Nat { @(`adapton(`counts)(c)) };
  let peekN = func(c : Symbol) : Nat { switch (A.peek(c)) { case (?n) n; case _ 0 } };
  A.reset();
''' + setcell + '''  let size = ''' + str(size) + '''; let k = ''' + str(k) + ''';
  let clock = func() : Nat { prim "clockMicros" () };
  let raw = R.generateRandomInput(10, size);
  let array = ''' + ('M.stickyInput(raw)' if STICKY else 'raw') + ''';
  // the element at the highest gap, by recursion (no var: always let, ^ticket(996))
  func highest(i : Nat, best : Nat, bestLevel : Nat) : Nat {
    if (i >= size) best
    else { let l = prim "symbolLevel" (raw[i].0); if (l > bestLevel) highest(i + 1, i, l) else highest(i + 1, best, bestLevel) }
  };
  let rootAt = highest(1, 1, 0);

  let rawVals = vals(raw, 0, []);
  // (Matthew: "is change propagation ever faster than doing the sort from scratch, in that same execution env (Fumola)?")
  // The from-scratch baseline: a plain merge sort written in Fumola, no thunks, names or graph, over the same values
  func mergeInto(l : [Nat], r : [Nat], i : Nat, j : Nat, acc : [Nat]) : [Nat] {
    if (i >= l.size()) prim "arrayConcat" (acc, prim "arraySlice" (r, j, r.size()))
    else if (j >= r.size()) prim "arrayConcat" (acc, prim "arraySlice" (l, i, l.size()))
    else if (l[i] <= r[j]) mergeInto(l, r, i + 1, j, prim "arrayPushBack" (acc, l[i]))
    else mergeInto(l, r, i, j + 1, prim "arrayPushBack" (acc, r[j]))
  };
  func plainSort(a : [Nat]) : [Nat] {
    if (a.size() <= 1) a else {
      let (l, r) = prim "arraySplitAt" (a, a.size() / 2);
      mergeInto(plainSort(l), plainSort(r), 0, 0, [])
    }
  };
  let tp0 = clock();
  let plainSorted = plainSort(rawVals);
  let tp1 = clock();
  let tn0 = clock();
  let nativeSorted = prim "arraySort" rawVals;
  let tn1 = clock();
  let tb0 = clock();
  let chunks = M.chunkInput(array, k);
  // the list's head in a pointer of its own, which the tree reads and a removal can edit: a removal from the first chunk
  // edits the head (it once began at the second cell, list!.next, and missed the first chunk's elements)
  let head = do within space `inputList { `inputHead := List.fromIter(chunks.vals()) };
  let tree_ = `LevelTreeFromList := thunk { do within space `inputTree { M.fromList(@(head)) } };
  let sorted_ = `Sorted := thunk { do within space `mergeSort { M.chunkTreeSort_(force tree_, k) } };
  let output_ = `Output := thunk { M.chunkStreamVals(force (force sorted_), []) };
  // (Matthew, 2026-12-09) the output as a level tree over the sorted stream, demanded at its root: demanding is
  // incremental too, so a repair's time is the edit's path, not a walk of every cell; in a space of its own
  let outTree_ = `OutTree := thunk { do within space `outputTree { M.chunkStreamTree(force (force sorted_)) } };
  let tree0 = force outTree_;
  let tb1 = clock();
  let out0 = force output_;
  let ok0 = out0 == nativeSorted and plainSorted == nativeSorted and M.chunkTreeVals(tree0, []) == nativeSorted;
  let built = A.Native.size(A.Native.nodeValsNow());
  let cellsOut = M.chunkStreamCells(force (force sorted_), 0);
  // the output checked both ways, after the clock: read out of the stream, and from the output tree
  func check(got : [Nat], p : Nat) : Text {
    let want = without(raw, raw[p].0, 0, []);
    if (got == want and M.chunkTreeVals(force outTree_, []) == want) "" else "WRONG"
  };
  let one = func(p : Nat) : Text {
    let s = ''' + ('M.stickySymbol(raw[p].0)' if STICKY else 'raw[p].0') + ''';
    A.scratch(thunk {
      let m0 = count(`forceBeginCacheMiss); let r0 = count(`reevaluations); let e0 = peekN(`chunkElements); let g0 = peekN(`chunkMerged);
      let t0 = clock();
      M.chunkRemove(head, s);
      // (a reader's question: how much is the graph, how much the work redone inside a chunk) the repair alone, to the
      // sorted stream of chunks, every cell forced; then reading it out, flattened into one array, every element in Fumola
      let _ = force outTree_;
      let tr = clock();
      let got = force output_;
      let t1 = clock();
      debug_show((t1 - t0, count(`forceBeginCacheMiss) - m0, count(`reevaluations) - r0, peekN(`chunkElements) - e0, peekN(`chunkMerged) - g0, tr - t0))
        # check(got, p)
    })
  };
  let out = "chunks " # debug_show(chunks.size()) # " cells " # debug_show(cellsOut) # " nodes " # debug_show(built)
 # " plain " # debug_show(tp1 - tp0)
    # " native " # debug_show(tn1 - tn0) # " build " # debug_show(tb1 - tb0) # (if ok0 "" else " WRONG")
    # " root " # debug_show(rootAt) # ":" # one(rootAt);''' + "".join(f'''
  let out = out # " " # debug_show({p}) # ":" # one({p});''' for p in positions) + (f'''
  func classify(i : Nat, bs : [Nat], ins : [Nat]) : ([Nat], [Nat]) {{
    if (i >= size) (bs, ins) else {{
      let s = raw[i].0;
      if (M.isSticky(s)) classify(i + 1, bs, ins)
      else if (prim "symbolLevel" s >= k * 262144) classify(i + 1, prim "arrayPushBack" (bs, i), ins)
      else classify(i + 1, bs, prim "arrayPushBack" (ins, i))
    }}
  }};
  func pick(a : [Nat], m : Nat, j : Nat, acc : [Nat]) : [Nat] {{
    if (j >= m or a.size() == 0) acc else {{
      let at = (j * a.size()) / m;
      if (at >= a.size()) acc else pick(a, m, j + 1, prim "arrayPushBack" (acc, a[at]))
    }}
  }};
  func runAll(ps : [Nat], j : Nat, tag : Text, acc : Text) : Text {{
    if (j >= ps.size()) acc else runAll(ps, j + 1, tag, acc # " " # tag # debug_show(ps[j]) # ":" # one(ps[j]))
  }};
  let (bs, ins) = classify(1, [], []);
  let out = runAll(pick(ins, {KINDS[1]}, 0, []), 0, "i", runAll(pick(bs, {KINDS[0]}, 0, []), 0, "b", out # " boundaries " # debug_show(bs.size())));''' if KINDS else '') + '''
  out
}''')
