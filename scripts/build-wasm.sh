#!/usr/bin/env bash
# Builds sldcheck for wasm32-wasi and shrinks it with wasm-opt.
#
# usage: scripts/build-wasm.sh [OUT.wasm]     (default: web/public/sldcheck.wasm)
#
# Needs ghc-wasm-meta (FLAVOUR=9.10); ~/.ghc-wasm/env is sourced when the tools
# are not on the PATH.

set -euo pipefail
out=$(realpath -m "${1:-$(dirname "$0")/../web/public/sldcheck.wasm}")
cd "$(dirname "$0")/.."

if ! command -v wasm32-wasi-cabal > /dev/null && [[ -f ~/.ghc-wasm/env ]]; then
  # shellcheck disable=SC1090
  source ~/.ghc-wasm/env
fi

wasm32-wasi-cabal build -v0 exe:sldcheck
mkdir -p "$(dirname "$out")"
wasm-opt -Oz "$(wasm32-wasi-cabal list-bin -v0 exe:sldcheck)" -o "$out"
echo "$out: $(stat -c%s "$out") bytes"
