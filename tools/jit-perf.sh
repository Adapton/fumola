#!/bin/bash
# ^ticket(1004) M4: a perf profile of report 87's bench program run mixed, many removals so the repairs dominate.
#   tools/jit-perf.sh target/release/fumola-mixed 10000 6 100
set -u
BIN=$1; N=$2; K=$3; COUNT=$4
cd "$(dirname "$0")/.."
WHICH=$(python3 -c "import random; print('at:' + ','.join(map(str, sorted(random.Random(7).sample(range(1, $N), $COUNT)))))")
STICKY=$((K + 3)) python3 tools/chunk-time-sweep.py inductive "$N" "$K" "$WHICH" > /tmp/prog.fumola
MODS=$(find fumola -name '*.fumola' | sort)
FUMOLA_JIT=1 FUMOLA_JIT_PERFMAP=1 perf record -F 1999 -o perf-$N-$K.data -- "$BIN" --log-warn eval "$(cat /tmp/prog.fumola)" -i $MODS > /tmp/out.txt 2> /tmp/err.txt
echo "exit $? $(tail -c 300 /tmp/err.txt)"
perf report -i perf-$N-$K.data --stdio --no-children --sort dso,sym 2>/dev/null | python3 tools/perf-buckets.py
