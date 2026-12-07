import sys, random, os
# ^report(85) (^tickets 990, 992): what a removal costs the incremental sort when it is REPAIRED, not run again: the sort is built
# once; then each removal is made inside A.scratch (Matthew, 2026-12-07: the primitive that snapshots the graph, does some work
# on it, and puts it back), where the input cell is removed, the output forced (realignment repairs what the removal reached),
# and the repair's own counters read; the scratch then puts the graph back for the next removal. Each repaired output is checked
# against the input's elements, sorted.
#   python3 tools/repair-sweep.py <strategy> <size> <count | all | at:p,q,...> > /tmp/x.fumola
# strategy: inductive, cartesian (lazyMergeSort_ over the level tree), treap (lazyTreapSort_), eager (eagerMergeSort). The
# balanced sorts are not here: they take the input's length as an argument, fixed when they are built, and a length kept up
# to date is a fold over the input that a removal re-walks.
# STICKY=L: sticky ancestors (^ticket(992)), as in tools/sort-diff-sweep.py.
# Each removal reports (misses, reevaluations, hits, edgesAligned, signalings): misses are thunks evaluated afresh (put again
# with a new body, or new), reevaluations are repairs that could not realign; together, the work redone.
strategy, size, count = sys.argv[1], int(sys.argv[2]), sys.argv[3]
STICKY = os.environ.get("STICKY")
rng = random.Random(7)
if count.startswith("at:"): positions = [int(p) for p in count[3:].split(",")]
elif count == "all": positions = list(range(2, size + 1))
else: positions = sorted(rng.sample(range(2, size + 1), int(count)))
setcell = "  let _ = `lazyMergeSort(`strategy) := #cartesian;\n" if strategy == "cartesian" else ""
if STICKY: setcell += f"  M.setStickyLevel({int(STICKY)});\n"
sort, vals = {
    "inductive": ("M.lazyMergeSort_(force tree_)", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "cartesian": ("M.lazyMergeSort_(force tree_)", "lazyVals(LazyList.takeN_(sorted, size).0, 0, [])"),
    "treap": ("M.lazyTreapSort_(force tree_)", "pairVals(M.treapToArray(force sorted), 0, [])"),
    "eager": ("M.eagerMergeSort(force tree_)", "pairVals(M.intoArray(sorted), 0, [])"),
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
  let sorted_ = `Sorted := thunk { do within space `mergeSort { ''' + sort + ''' } };
  let output_ = `Output := thunk { let sorted = force sorted_; ''' + vals + ''' };
  let _ = force output_;
  // (a counter, read with @ as levelTree's realignCounts reads it; the edge it records is discarded with the scratch)
  let count = func(c : Symbol) : Nat { @(`adapton(`counts)(c)) };
  let one = func(p : Symbol) : Text {
    A.scratch(thunk {
      let m0 = count(`forceBeginCacheMiss); let r0 = count(`reevaluations); let h0 = count(`forceBeginCacheHit);
      let a0 = count(`edgesAligned); let s0 = count(`signalings);
      do ? {
        let editor = List.Edit.cursor(list!.next);
        let editor = List.Edit.gotoSymbol(editor, ''' + own + ''')!;
        List.Edit.remove(editor);
      };
      let got = force output_;
      let ok = got == expected(raw, p, 0, []);
      debug_show((count(`forceBeginCacheMiss) - m0, count(`reevaluations) - r0, count(`forceBeginCacheHit) - h0,
                  count(`edgesAligned) - a0, count(`signalings) - s0)) # (if ok "" else "WRONG")
    })
  };
  var out = "root " # debug_show(rootOf) # ":" # one(rootOf);''' + "".join(f'''
  out := out # " " # debug_show({p}) # ":" # one({p});''' for p in positions) + '''
  out
}''')
