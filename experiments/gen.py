#!/usr/bin/env python3
"""The experiment as a Fumola program (for fumola-eval, run from the Fumola checkout's root, every .fumola file imported):
the same steps the Rust and OCaml drivers take, in the same order. It prints, with prim "print", one line per
force of the output ("OUT [..]", the sorted output's values) and last the history ("HISTORY {..}"), written by
adapton.fumola's IntoJSON.

  python3 experiments/gen.py experiments.json NAME > program.fumola"""
import json, sys

ex = next(e for e in json.load(open(sys.argv[1])) if e["name"] == sys.argv[2])
HISTORY = '  let h = A.peekHistory();\n  prim "print" ("HISTORY {{ \\"events\\": \\n" # A.IntoJSON.fromEvents(h.events) # "\\n,\\n\\"nodes\\": \\n" # A.IntoJSON.fromNodeHistoryItems(h.nodes) # "\\n,\\n\\"edges\\": \\n" # A.IntoJSON.fromEdgeHistoryItems(h.edges) # "\\n\\n}}");'

if ex.get("kind") == "listtree":
    # (the list-tree experiments: fumola/collections/listTree.fumola, adapton-ml's List_tree, run as
    # adapton-ml/experiments/listtree.ml's history subcommand runs it, step for step. The driver's own record of the list (each
    # position's neighbours, positions by symbol) is kept here, outside the semantics: the cell before an element is
    # named, not found by a walk. Symbols are positions + 1, as randomInput numbers them. The OUT lines read the output
    # tree with peek.)
    if ex["mode"] not in ("list", "tree", "sort-list", "sort-tree"):
        sys.exit(3)
    n, k, seed = ex["n"], ex["k"], ex["seed"]
    # (sort-list, sort-tree: the merge sort on the list tree, LT.sortTree where the others have LT.outTree)
    sort, tree_mode = ex["mode"].startswith("sort-"), ex["mode"] in ("tree", "sort-tree")
    made = (lambda t: f"LT.sortTree({k}, MS.natLe, {t})") if sort else (lambda t: f"LT.outTree({t})")
    out = 'prim "print" ("OUT " # debug_show (LT.peekVals(o)));'
    prev, nxt = list(range(-1, n - 1)), [i + 1 if i + 1 < n else -1 for i in range(n)]
    cell = lambda i: "head" if i < 0 else f"A.pointer(`inputList({i + 1}))"
    steps = []
    for p, v in ex["edits"]:
        if tree_mode:
            edit = f"LT.remove(pos, `inputTree, root, {p + 1})" if v == "remove" else f"LT.replace(pos, root, {p + 1}, {v})"
        elif v == "remove":
            edit = f"let c = {cell(prev[p])}; let d = @({cell(p)}); c := d"
        else:
            edit = f"let c = {cell(prev[p])}; c := ?{{ element = {v}; symbol = {p + 1}; next = {cell(p)} }}"
        steps.append(f'  A.timeBegin("edit");\n  do {{ {edit} }};\n  let _ = A.timeEnd("edit");\n'
                     f'  A.timeBegin("repair");\n  let o = force out;\n  let _ = A.timeEnd("repair");\n  {out}')
        if v == "remove":
            if prev[p] >= 0: nxt[prev[p]] = nxt[p]
            if nxt[p] >= 0: prev[nxt[p]] = prev[p]
    if tree_mode:
        first = ('  let root = `treeRoot := force tree;\n  let _ = A.timeEnd("inputTree");\n'
                 '  let out = `OutTree := thunk { do within space `outputTree { ' + made("@ root") + ' } };')
    else:
        first = ('  let _ = force tree;\n  let _ = A.timeEnd("inputTree");\n'
                 '  let out = `OutTree := thunk { do within space `outputTree { ' + made("force tree") + ' } };')
    nl = "\n"
    print(f'''import A "fumola/system/adapton";
import LT "fumola/collections/listTree";
import List "fumola/collections/List";
import R "fumola/collections/randomInput";{nl + 'import MS "fumola/examples/mergeSort/mergeSort";' if sort else ""}
do {{
  A.reset();
  func pos(s : Nat) : Nat {{ s - 1 }};
  let raw = R.generateRandomInput({seed}, {n});
  let head = do within space `inputList {{ `inputHead := List.fromIter(raw.vals()) }};
  let _ = LT.makeNil();
  let tree = `InTree := thunk {{ do within space `inputTree {{ LT.fromList({k}, head) }} }};
  A.timeBegin("inputTree");
{first}
  A.timeBegin("outputTree");
  let o = force out;
  let _ = A.timeEnd("outputTree");
  {out}
{nl.join(steps)}
{HISTORY.format()}
  ()
}}''')
    sys.exit(0)

if ex.get("kind") == "typecheck":
    # (the type-checking experiment: fumola/examples/typecheck/typecheck.fumola, a port of adapton-ml/experiments/typecheck.ml,
    # prints the OUT lines; its hash trie and loop are fumola/collections/hashTrie.fumola and loop.fumola)
    edits = ", ".join(f'({i}, "{kind}")' for i, kind in ex["edits"])
    print(f'''import A "fumola/system/adapton";
import T "fumola/examples/typecheck/typecheck";
do {{
  A.reset();
  T.run({"true" if ex["shape"] == "large" else "false"}, {ex["n"]}, {ex["k"]}, [{edits}]);
{HISTORY.format()}
  ()
}}''')
    sys.exit(0)

k, s, n, seed = ex["k"], ex["sticky_above"], ex["n"], ex["seed"]
out = 'prim "print" ("OUT " # debug_show (M.chunkTreeVals(force outTree, [])));'
removals = "\n".join(f"  M.chunkRemove(head, M.stickySymbol(raw[{p}].0));\n  {out}" for p in ex["removals"])
print(f'''import A "fumola/system/adapton";
import M "fumola/collections/levelTree";
import List "fumola/collections/List";
import R "fumola/collections/randomInput";
import MS "fumola/examples/mergeSort/mergeSort";
do {{
  A.reset();
  M.setStickyLevel({k + s});
  let raw = R.generateRandomInput({seed}, {n});
  let chunks = M.chunkInput(M.stickyInput(raw), {k});
  let head = do within space `inputList {{ `inputHead := List.fromIter(chunks.vals()) }};
  let sorted = do within space `mergeSort {{ M.balancedChunkSortBy_(head, {k}, MS.natLe) }};
  let outTree = `OutTree := thunk {{ do within space `outputTree {{ M.chunkStreamTree(force sorted) }} }};
  {out}
{removals}
  let h = A.peekHistory();
  prim "print" ("HISTORY {{ \\"events\\": \\n" # A.IntoJSON.fromEvents(h.events) # "\\n,\\n\\"nodes\\": \\n" # A.IntoJSON.fromNodeHistoryItems(h.nodes) # "\\n,\\n\\"edges\\": \\n" # A.IntoJSON.fromEdgeHistoryItems(h.edges) # "\\n\\n}}");
  ()
}}''')
