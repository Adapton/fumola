import sys, random
# ^report(85) (^ticket(990)): what an edit costs a sort maintained as a treap (fumola/collections/Treap.fumola). Build the
# treap from the input once (seed 10, as every other bench here), then, for each position, delete that element and insert it
# again, counting the node reads and writes of each (Treap's own counters, in `read` and `make`), and every CHECK-th time that
# the tree is back to exactly the shape it had (the treap is canonical, so it must be). The root (the highest priority) first.
#   python3 tools/treap-update-bench.py <naming> <size> [count|all] [check-every] > /tmp/x.fumola
# naming: element (each element's node is one cell, overwritten) or content (a node is named by a hash of its symbol and its
# children's names, persistent)
naming, size = sys.argv[1], int(sys.argv[2])
count = sys.argv[3] if len(sys.argv) > 3 else "all"
check = int(sys.argv[4]) if len(sys.argv) > 4 else 50
positions = list(range(1, size + 1)) if count == "all" else sorted(random.Random(7).sample(range(1, size + 1), int(count)))
print('''import A "fumola/system/adapton";
import T "fumola/collections/Treap";
import R "fumola/collections/randomInput";
do {
  A.reset();
  T.setNaming(#''' + naming + ''');
  let size = ''' + str(size) + ''';
  let input = R.generateRandomInput(10, size);
  let (r0, w0) = T.counts();
  let t = T.fromArray(input);
  let (r1, w1) = T.counts();
  let s0 = T.shape(t);
  let depth = T.depth(t);
  let rootSym = switch t { case (?p) { (@(p)).symbol }; case null 0 };
  // (one position: delete it and insert it back; the reads and writes of each)
  let one = func(i : Nat) : (Nat, Nat, Nat, Nat) {
    let (sym, x) = input[i - 1];
    let (ra, wa) = T.counts();
    let t1 = T.delete(t, x, sym);
    let (rb, wb) = T.counts();
    let t2 = T.insert(t1, x, sym);
    let (rc, wc) = T.counts();
    if (i % ''' + str(check) + ''' == 0 or sym == rootSym) { assert (T.shape(t2) == s0) };
    (rb - ra, wb - wa, rc - rb, wc - wb)
  };
  let root = one(rootSym);
  var n = 0; var sdr = 0; var sdw = 0; var sir = 0; var siw = 0;
  var mdr = 0; var mdw = 0; var miw = 0; var mdwAt = 0; var miwAt = 0;
  for (i in [''' + ",".join(map(str, positions)) + '''].vals()) {
    let (dr, dw, ir, iw) = one(i);
    n += 1; sdr += dr; sdw += dw; sir += ir; siw += iw;
    if (dr > mdr) { mdr := dr };
    if (dw > mdw) { mdw := dw; mdwAt := i };
    if (iw > miw) { miw := iw; miwAt := i };
  };
  "size " # debug_show(size) # " depth " # debug_show(depth) # " build reads " # debug_show(r1 - r0) # " writes " # debug_show(w1 - w0)
  # " root " # debug_show(rootSym) # " (delete reads, writes, insert reads, writes) " # debug_show(root)
  # " positions " # debug_show(n) # " delete mean reads " # debug_show(sdr * 100 / n) # "/100 writes " # debug_show(sdw * 100 / n)
  # "/100 max reads " # debug_show(mdr) # " max writes " # debug_show(mdw) # " at " # debug_show(mdwAt)
  # " insert mean reads " # debug_show(sir * 100 / n) # "/100 writes " # debug_show(siw * 100 / n) # "/100 max writes "
  # debug_show(miw) # " at " # debug_show(miwAt)
}''')
