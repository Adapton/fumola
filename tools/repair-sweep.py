import sys, random, os
# ^report(85) (^tickets 990, 992): what a removal costs the incremental sort when it is REPAIRED, not run again: the sort is built
# once; then each removal is made inside A.scratch (Matthew, 2026-12-07: the primitive that snapshots the graph, does some work
# on it, and puts it back), where the input cell is removed, the output forced (realignment repairs what the removal reached),
# and the repair's own counters read; the scratch then puts the graph back for the next removal. Each repaired output is checked
# against the input's elements, sorted.
#   python3 tools/repair-sweep.py <strategy> <size> <count | all | at:p,q,...> > /tmp/x.fumola
# strategy: inductive, cartesian (lazyMergeSort_ over the level tree), treap (lazyTreapSort_), eager (eagerMergeSort);
# balanced, balanced-cartesian, balanced-treap (^ticket(995)): the balanced cut over the input list, its length the level
# tree's size (levelTree.treeSize, a size at each node), so a removal changes O(log n) size cells and the sort sees the new
# length; plus the placeholders (STICKY), empty leaves to the tree, cells to the cut, never removed.
# STICKY=L: sticky ancestors (^ticket(992)), as in tools/sort-diff-sweep.py.
# The line starts with the graph's size after the build (nodes) and the input's cells (elements plus placeholders).
# Each removal reports (misses, reevaluations, hits, edgesAligned, signalings, elements sorted in chunks, chunks sorted,
# elements merged by chunk-stream merges): misses are thunks evaluated afresh (put again
# with a new body, or new), reevaluations are repairs that could not realign; together, the work redone.
strategy, size, count = sys.argv[1], int(sys.argv[2]), sys.argv[3]
STICKY = os.environ.get("STICKY")
rng = random.Random(7)
if count.startswith("at:"): positions = [int(p) for p in count[3:].split(",")]
elif count == "all": positions = list(range(2, size + 1))
else: positions = sorted(rng.sample(range(2, size + 1), int(count)))
setcell = "  let _ = `lazyMergeSort(`strategy) := #cartesian;\n" if strategy in ("cartesian", "chunked-cartesian", "stream-cartesian", "balanced-cartesian") else ""
if STICKY: setcell += f"  M.setStickyLevel({int(STICKY)});\n"
sort, vals = {
    "inductive": ("M.lazyMergeSort_(force tree_)", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "cartesian": ("M.lazyMergeSort_(force tree_)", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "treap": ("M.lazyTreapSort_(force tree_)", "pairVals(M.treapToArray(force sorted), 0, [])"),
    "eager": ("M.eagerMergeSort(force tree_)", "pairVals(M.intoArray(sorted), 0, [])"),
    # ^ticket(995): the balanced sorts, their length the tree's size (size_, below)
    "balanced": ("M.balancedMergeSort_(list, (force size_) + (array.size() - raw.size()))", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "balanced-cartesian": ("M.balancedMergeSort_(list, (force size_) + (array.size() - raw.size()))", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "balanced-treap": ("M.balancedTreapSort_(list, (force size_) + (array.size() - raw.size()))", "pairVals(M.treapToArray(force sorted), 0, [])"),
    # ^ticket(996): CHUNK=K, subtrees below level K sorted as one chunk (levelTree.chunkedMergeSort_)
    "chunked-inductive": (f"M.chunkedMergeSort_(force tree_, {int(os.environ.get('CHUNK', '0'))})", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "chunked-cartesian": (f"M.chunkedMergeSort_(force tree_, {int(os.environ.get('CHUNK', '0'))})", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    # ^ticket(996), the second half: chunk streams, merges a chunk at a time (levelTree.chunkStreamSort_)
    "stream-inductive": (f"M.chunkStreamSort_(force tree_, {int(os.environ.get('CHUNK', '0'))})", "M.chunkStreamVals(force sorted, [])"),
    "stream-cartesian": (f"M.chunkStreamSort_(force tree_, {int(os.environ.get('CHUNK', '0'))})", "M.chunkStreamVals(force sorted, [])"),
}[strategy]
own = "M.stickySymbol(p)" if STICKY else "p"
print('''import A "fumola/system/adapton";
import M "fumola/collections/levelTree";
import List "fumola/collections/List";
import LazyList "fumola/collections/LazyList";
import R "fumola/collections/randomInput";
do {
  func lazyVals(cells : [(Any, Symbol, Nat)], i : Nat, acc : [Nat]) : [Nat] {
    if (i >= cells.size()) acc else lazyVals(cells, i + 1, acc # [cells[i].2])
  };
  func pairVals(cells : [(Symbol, Nat)], i : Nat, acc : [Nat]) : [Nat] {
    if (i >= cells.size()) acc else pairVals(cells, i + 1, acc # [cells[i].1])
  };
  // (the input's elements without the one at symbol p, sorted: what a repaired output must be)
  func expected(raw : [(Symbol, Nat)], p : Symbol, i : Nat, acc : [Nat]) : [Nat] {
    if (i >= raw.size()) prim "arraySort" acc
    else expected(raw, p, i + 1, if (raw[i].0 == p) acc else acc # [raw[i].1])
  };
  A.reset();
''' + setcell + '''  let size = ''' + str(size) + ''';
  let raw = R.generateRandomInput(10, size);
  let array = ''' + ("M.stickyInput(raw)" if STICKY else "raw") + ''';
  let rootOf = do {
    var i = 2; var best = 2; var bestLevel = 0;
    while (i <= size) { let l = prim "symbolLevel" i; if (l > bestLevel) { bestLevel := l; best := i }; i += 1 };
    best
  };
  let list_ = `ListFromArray := thunk { do within space `inputList { List.fromIter(array.vals()) } };
  let list = force list_;
  let tree_ = `LevelTreeFromList := thunk { do within space `inputTree { M.fromList(list) } };
  let size_ = `TreeSize := thunk { do within space `treeSize { M.treeSize(force tree_) } };
  let sorted_ = `Sorted := thunk { do within space `mergeSort { ''' + sort + ''' } };
  let output_ = `Output := thunk { let sorted = force sorted_; ''' + vals + ''' };
  let _ = force output_;
  // (a counter, read with @ as levelTree's realignCounts reads it; the edge it records is discarded with the scratch)
  let count = func(c : Symbol) : Nat { @(`adapton(`counts)(c)) };
  // (^ticket(996) the elements chunks sorted, a counter peeked, so reading it records no edge)
  let chunked = func() : Nat { switch (A.peek(`chunkElements)) { case (?n) n; case _ 0 } };
  let chunkCount = func() : Nat { switch (A.peek(`chunks)) { case (?n) n; case _ 0 } };
  let merged = func() : Nat { switch (A.peek(`chunkMerged)) { case (?n) n; case _ 0 } };
  let one = func(p : Symbol) : Text {
    A.scratch(thunk {
      let m0 = count(`forceBeginCacheMiss); let r0 = count(`reevaluations); let h0 = count(`forceBeginCacheHit);
      let a0 = count(`edgesAligned); let s0 = count(`signalings); let e0 = chunked(); let c0 = chunkCount(); let g0 = merged();
      do ? {
        let editor = List.Edit.cursor(list!.next);
        let editor = List.Edit.gotoSymbol(editor, ''' + own + ''')!;
        List.Edit.remove(editor);
      };
      let got = force output_;
      let ok = got == expected(raw, p, 0, []);
      debug_show((count(`forceBeginCacheMiss) - m0, count(`reevaluations) - r0, count(`forceBeginCacheHit) - h0,
                  count(`edgesAligned) - a0, count(`signalings) - s0, chunked() - e0, chunkCount() - c0, merged() - g0)) # (if ok "" else "WRONG")
    })
  };
  // (the graph a run from scratch builds, in nodes, and the input's cells: elements plus placeholders)
  let built = A.Native.size(A.Native.nodeValsNow());
  var out = "nodes " # debug_show(built) # " cells " # debug_show(array.size()) # " root " # debug_show(rootOf) # ":" # one(rootOf);''' + "".join(f'''
  out := out # " " # debug_show({p}) # ":" # one({p});''' for p in positions) + '''
  out
}''')
