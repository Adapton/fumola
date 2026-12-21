# Follow a type error through three edits

Run this small example from the repository root. It uses the same checker as the standard’s `typecheck` experiment with the first three edits. Eight pairs give sixteen definitions. Each `b` uses its corresponding `a` and the preceding `b`, starting with zero.

```sh
cargo +nightly build --release -p fumola --bin fumola-eval
printf '%s\n' '[{"name":"typecheck","kind":"typecheck","shape":"small","n":8,"k":0,"edits":[[0,"same"],[0,"new"],[0,"orig"]]}]' > /tmp/adapton-typecheck.json
python3 experiments/run.py /tmp/adapton-typecheck.json typecheck /tmp/adapton-out
```

Read the first two entries of each answer. The checker encodes each definition as `100 × type code + error count`. Int has code 0 and Float has code 1.

| Demand | Definition of `a0` | `a0`, `b0` | What changed |
|---|---|---|---|
| Initial | `0` | `0, 0` | Both are integers. |
| Same type | `0 + 1000` | `0, 0` | The expression changed, but its type stayed Int. |
| New type | `1.5` | `100, 1` | Integer addition flags the Float operand. Its result is still Int. |
| Restore | `0` | `0, 0` | The error disappears. |

The runner saves the generated program, answers and history under `/tmp/adapton-out`.

## Read the implementation

Open the generated `program.fumola` beside the [generator](experiments/gen.py). Follow `T.run` into the checker to see how each step passes a new context to the next definition.

- [Type checker](fumola/examples/typecheck/typecheck.fumola) · [Hash trie](fumola/collections/hashTrie.fumola)
- [Driver](experiments/run.py)
- [List trees and merge sort](fumola/collections/listTree.fumola)
- [Chunking and trie grid](tools/check-v6.py)
- [QuickHull and mergeSort checkpoint driver](tools/check-v8.py)
- [Agreement runner](.github/workflows/consensus.yml)
- [Merge sort](fumola/examples/mergeSort/mergeSort.fumola) · [Loop](fumola/collections/loop.fumola)

The checkpoint driver executes bounded plans. QuickHull removes point 6 and restores it. The sort changes one key and restores it. Check [the settled frames](https://github.com/Adapton/adapton-consensus/blob/v8/standard/settled-v8.md) to see why a new version can still contain an equal value.

The [shared manifest](https://github.com/Adapton/adapton-consensus/blob/v8/experiments.json) also covers two rename workloads and scope changes. The [trie grid](https://github.com/Adapton/adapton-consensus/blob/v8/standard/general-chunking.md) varies the chunk boundaries and the branching layout. [Watch type checking after an edit](https://adapton.github.io/adapton-reports/026/#movie).
