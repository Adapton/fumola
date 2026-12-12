import sys
# ^report(85) experiment 2 (^ticket(990)): the two-run node diff of tools/native-diff-bench.py, one removal, for mergeSort's merge
# network under a strategy: inductive, cartesian (lazyMergeSort_ with the strategy cell set) or balanced (balancedMergeSort_, the
# highest gap in each run's middle third). The removal is the root's symbol (the highest-level gap in range, as every earlier table
# used) or, with a third argument, the symbol of that position.
#   python3 tools/balanced-diff-bench.py <strategy> <size> [position] > /tmp/x.fumola
strategy, size = sys.argv[1], sys.argv[2]
pos = sys.argv[3] if len(sys.argv) > 3 else None
setcell = {"inductive": "", "cartesian": "    let _ = `lazyMergeSort(`strategy) := #cartesian;\n", "balanced": "", "balanced-cartesian": "    let _ = `lazyMergeSort(`strategy) := #cartesian;\n"}[strategy]
sortline = ("    let n = switch remove { case null size; case _ size - 1 };\n"
            "    let sorted_ = do within space `mergeSort { M.balancedMergeSort_(list, n) };\n") if strategy.startswith("balanced") else \
           "    let sorted_ = do within space `mergeSort { M.lazyMergeSort_(tree) };\n"
which = f"{pos}" if pos else "rootOf"
print('''import A "fumola/system/adapton";
import M "fumola/collections/levelTree";
import List "fumola/collections/List";
import LazyList "fumola/collections/LazyList";
import R "fumola/collections/randomInput";
do {
  let seed = 10;
  let size = ''' + size + ''';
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
''' + setcell + '''    let array = R.generateRandomInput(seed, size);
    let list_ = `ListFromArray := thunk {
      do within space `inputList { List.fromIter(array.vals()) }
    };
    let list = force list_;
    do ? {
      let editor = List.Edit.cursor(list!.next);
      let editor = List.Edit.gotoSymbol(editor, remove!)!;
      List.Edit.remove(editor);
    };
    let tree_ = `LevelTreeFromList := thunk {
      do within space `inputTree { M.fromList(list) }
    };
    let tree = force tree_;
''' + sortline + '''    let _ = LazyList.takeN_(sorted_, size);
    A.Diff.nodeValsFromNodes(A.peekHistory().nodes)
  };
  let l = run(null); let r = run(?''' + which + ''');
  let d = A.Diff.nodeValsDiff(l, r);
  (d.equal.size(), d.notEqual.size(), d.onlyLeft.size(), d.onlyRight.size())
}''')
