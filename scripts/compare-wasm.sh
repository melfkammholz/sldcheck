#!/usr/bin/env bash
# Runs every example through the native sldcheck and the wasm build (under
# wasmtime) and checks that stdout, stderr and the exit status are identical.
#
# usage: scripts/compare-wasm.sh [SLDCHECK.wasm]
#
# Without an argument, both binaries are built with cabal and wasm32-wasi-cabal
# (source ~/.ghc-wasm/env first). Exit status 0 if all outputs match.

set -euo pipefail
cd "$(dirname "$0")/.."

if [[ $# -ge 1 ]]; then
  wasm=$1
else
  wasm32-wasi-cabal build -v0 exe:sldcheck
  wasm=$(wasm32-wasi-cabal list-bin -v0 exe:sldcheck)
fi
cabal build -v0 exe:sldcheck
native=$(cabal list-bin -v0 exe:sldcheck)

tmp=$(mktemp -d)
trap 'rm -rf "$tmp"' EXIT

# The examples directory is preopened under its own name, so the paths in the
# diagnostics are the same for both binaries.
run_native() { "$native" "$@"; }
run_wasm()   { wasmtime run --dir examples "$wasm" "$@"; }

fails=0
runs=0

# compare NAME STDIN ARGS...
compare() {
  local name=$1 input=$2; shift 2
  local n=$tmp/native w=$tmp/wasm
  runs=$((runs + 1))
  set +e
  run_native "$@" < "$input" > "$n.out" 2> "$n.err"; echo $? > "$n.code"
  run_wasm   "$@" < "$input" > "$w.out" 2> "$w.err"; echo $? > "$w.code"
  set -e
  local bad=()
  cmp -s "$n.out"  "$w.out"  || bad+=(stdout)
  cmp -s "$n.err"  "$w.err"  || bad+=(stderr)
  cmp -s "$n.code" "$w.code" || bad+=("exit $(cat "$n.code") vs $(cat "$w.code")")
  if [[ ${#bad[@]} -eq 0 ]]; then
    printf 'ok    %s\n' "$name"
  else
    fails=$((fails + 1))
    printf 'FAIL  %s (%s)\n' "$name" "$(IFS=,; echo "${bad[*]}")"
    for s in out err; do
      if ! cmp -s "$n.$s" "$w.$s"; then
        diff -u --label native --label wasm "$n.$s" "$w.$s" | head -20 | sed 's/^/      /'
      fi
    done
  fi
}

compare "--version" /dev/null --version

for tree in examples/*.sld; do
  base=$(basename "$tree" .sld)
  prog=examples/$base.pl
  # ancestor-split.sld etc. go with ancestor.pl, as in test/Spec.hs
  [[ -f $prog ]] || prog=examples/${base%%-*}.pl
  compare "$base"                 /dev/null "$tree" "$prog"
  compare "$base --json"          /dev/null --json "$tree" "$prog"
  compare "$base --json --require-answers --allow-anonymous" \
                                  /dev/null --json --require-answers --allow-anonymous "$tree" "$prog"
  compare "$base --tree"          /dev/null --tree "$tree" "$prog"
  compare "$base --syntax --json" /dev/null --syntax --json "$tree"
  compare "$base --tree (stdin)"  "$tree"   --tree - "$prog"
done

echo
if [[ $fails -eq 0 ]]; then
  echo "all $runs runs identical"
else
  echo "$fails of $runs runs differ"
  exit 1
fi
