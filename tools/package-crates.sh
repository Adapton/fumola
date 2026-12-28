#!/usr/bin/env bash
# Run from the checkout root with nightly Rust. Keep the staged modules only
# for packaging so the checkout continues to use the original sources.
set -euo pipefail
test -f fumola/system/adapton.fumola
mkdir crates/fumola/fumola
trap 'rm -rf crates/fumola/fumola' EXIT
cp -R fumola/. crates/fumola/fumola/
cargo package --allow-dirty --no-verify -p fumola_syntax -p fumola_parser -p fumola_semantics -p fumola -p fumola_proc_macro
