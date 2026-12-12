import sys, random, os
# ^report(85) (^ticket(990)): change size over many removals at one input size. One run of the whole sort with nothing removed,
# then one run per removal, each diffed against the first by tools/balanced-diff-bench.py's measure: (equal, notEqual, onlyLeft,
# onlyRight) over the nodes of the two runs. "root" is the symbol of the highest-level gap; the rest are positions drawn at random
# (a fixed seed), which knows nothing of the levels, so their mean is the expected cost of an edit made without regard to the hash.
#   python3 tools/sort-diff-sweep.py <strategy> <size> <count | at:p,q,...> [seed] > /tmp/x.fumola
# strategy: treap, balanced-treap (lazyTreapSort_, balancedTreapSort_: lazy treap unions named by the pair of roots), inductive, cartesian (lazyMergeSort_), balanced, balanced-cartesian (balancedMergeSort_), eager (eagerMergeSort:
# merges are treap unions, appendSorted, and the sorted result is the canonical level tree of the sorted sequence)
strategy, size, count = sys.argv[1], int(sys.argv[2]), sys.argv[3]
rng = random.Random(int(sys.argv[4]) if len(sys.argv) > 4 else 7)
positions = [int(p) for p in count[3:].split(",")] if count.startswith("at:") else sorted(rng.sample(range(2, size + 1), int(count)))
setcell = "    let _ = `lazyMergeSort(`strategy) := #cartesian;\n" if strategy in ("cartesian", "balanced-cartesian") else ""
# STICKY=L: sticky ancestors (^ticket(992)), gaps whose symbol's first level sample is L or more stay when their element goes;
# the input gets a placeholder before each sticky element, and a removal removes the element's own cell. Unset, the program
# is exactly what it was. PLACEHOLDER=gone also removes a sticky element's placeholder: the two runs are then those of
# inserting a sticky element (its placeholder and itself), read in reverse.
STICKY = os.environ.get("STICKY")
if STICKY: setcell += f"    M.setStickyLevel({int(STICKY)});\n"
NLINE = (("    let n = switch remove { case null array.size(); case (?r) { if (M.isSticky(r)) array.size() - 2 else array.size() - 1 } };\n"
          if os.environ.get("PLACEHOLDER") == "gone" else
          "    let n = switch remove { case null array.size(); case _ array.size() - 1 };\n") if STICKY
         else "    let n = switch remove { case null size; case _ size - 1 };\n")
if strategy in ("balanced", "balanced-cartesian"):
    sortline = (NLINE +
                "    let sorted_ = do within space `mergeSort { M.balancedMergeSort_(list, n) };\n"
                "    let _ = LazyList.takeN_(sorted_, size);\n")
elif strategy == "treap":
    sortline = ("    let sorted_ = do within space `mergeSort { M.lazyTreapSort_(tree) };\n"
                "    let _ = M.treapTakeN(force sorted_, size);\n")
elif strategy == "balanced-treap":
    sortline = (NLINE +
                "    let sorted_ = do within space `mergeSort { M.balancedTreapSort_(list, n) };\n"
                "    let _ = M.treapTakeN(force sorted_, size);\n")
elif strategy == "eager":
    sortline = "    let _ = do within space `mergeSort { M.eagerMergeSort(tree) };\n"
else:
    sortline = ("    let sorted_ = do within space `mergeSort { M.lazyMergeSort_(tree) };\n"
                "    let _ = LazyList.takeN_(sorted_, size);\n")
removals = "".join(f'''
  out := out # " " # debug_show({p}) # ":" # debug_show(prim "symbolLevel" {p}) # ":" # one(?{p});''' for p in positions)
print('''import A "fumola/system/adapton";
import M "fumola/collections/levelTree";
import List "fumola/collections/List";
import LazyList "fumola/collections/LazyList";
import R "fumola/collections/randomInput";
do {
  let seed = 10;
  let size = ''' + str(size) + ''';
  let rootOf = do {
    var i = 2; var best = 2; var bestLevel = 0;
    while (i <= size) {
      let l = prim "symbolLevel" i;
      if (l > bestLevel) { bestLevel := l; best := i };
      i += 1
    };
    best
  };
  let run = func(remove : ?Symbol) {
    A.reset();
''' + setcell + '''    let array = ''' + ('M.stickyInput(R.generateRandomInput(seed, size))' if STICKY else 'R.generateRandomInput(seed, size)') + ''';
    let list_ = `ListFromArray := thunk {
      do within space `inputList { List.fromIter(array.vals()) }
    };
    let list = force list_;
    do ? {
      let editor = List.Edit.cursor(list!.next);
      let editor = List.Edit.gotoSymbol(editor, ''' + ('M.stickySymbol(remove!)' if STICKY else 'remove!') + ''')!;
      List.Edit.remove(editor);
''' + ('''      if (M.isSticky(remove!)) {
        let e2 = List.Edit.gotoSymbol(List.Edit.cursor(list!.next), remove!)!;
        List.Edit.remove(e2);
      };
''' if os.environ.get("PLACEHOLDER") == "gone" else '') + '''    };
    let tree_ = `LevelTreeFromList := thunk {
      do within space `inputTree { M.fromList(list) }
    };
    let tree = force tree_;
''' + sortline + '''    A.Diff.nodeValsFromNodes(A.peekHistory().nodes)
  };
  let base = run(null);
  let one = func(remove : ?Symbol) : Text {
    let d = A.Diff.nodeValsDiff(base, run(remove));
    debug_show((d.equal.size(), d.notEqual.size(), d.onlyLeft.size(), d.onlyRight.size()))
  };
  var out = "none:" # one(null) # " root " # debug_show(rootOf) # ":" # debug_show(prim "symbolLevel" rootOf) # ":" # one(?rootOf);''' + removals + '''
  out
}''')
