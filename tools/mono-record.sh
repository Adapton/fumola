#!/bin/sh
# ^ticket(1005): record the bodies today's compiler makes on report 87's bench configurations (FUMOLA_JIT_DUMP), for
# tools/mono-link.py.   tools/mono-record.sh target/release/fumola-mixed <dump dir> 500:9 1000:10 10000:6,14
set -e
BIN=$1; DUMP=$2; shift 2
mkdir -p "$DUMP"
MODS=$(find fumola -name '*.fumola' | sort)
for spec in "$@"; do
  size=${spec%%:*}; for k in $(echo ${spec#*:} | tr ',' ' '); do
    prog=$(STICKY=$((k + 3)) python3 tools/chunk-time-sweep.py inductive $size $k 5)
    FUMOLA_JIT=1 FUMOLA_JIT_DUMP="$DUMP" "$BIN" --log-warn eval "$prog" -i $MODS > /dev/null
  done
done
ls "$DUMP" | wc -l
