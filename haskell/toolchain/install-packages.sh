#!/bin/sh
# Build the pinned Hackage libraries into the wasm package store.
# A solution compiles with wasm32-wasi-ghc, which does not run Cabal, so the
# store database has to sit on GHC_PACKAGE_PATH next to the boot libraries.
set -eu

# Image RUN steps do not use the entrypoint, so the wasm compilers are not on PATH yet.
. /opt/ghc-wasm/env

cd /tmp/aoc-packages

wasm32-wasi-cabal update
wasm32-wasi-cabal build \
    --disable-tests \
    --disable-benchmarks \
    --disable-shared \
    --disable-library-for-ghci \
    --only-dependencies \
    all

db=$(find /opt/ghc-wasm/.cabal/store -type d -name package.db)
lines=$(printf '%s\n' "$db" | grep -c .)
if [ "$lines" -ne 1 ]; then
    echo "expected one Cabal package database" >&2
    printf '%s\n' "$db" >&2
    exit 1
fi

# A trailing colon keeps the compiler's own package database.
export GHC_PACKAGE_PATH="${db}:"
printf 'export GHC_PACKAGE_PATH=%s:\n' "$db" >> /opt/ghc-wasm/env

# cabal install --lib is not used. Drop a default environment if one appears,
# because that file would hide every boot library it does not list.
rm -rf /root/.ghc

wasm32-wasi-ghc -O0 -outputdir /tmp/ghc-smoke -o /tmp/smoke.wasm /tmp/aoc-packages/smoke/Main.hs
wasmtime /tmp/smoke.wasm
rm -rf /tmp/ghc-smoke /tmp/smoke.wasm
