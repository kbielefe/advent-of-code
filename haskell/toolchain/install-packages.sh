#!/bin/sh
# Build the pinned Hackage libraries into the Cabal store.
# A solution compiles with ghc, which does not run Cabal, so the store
# database has to sit on GHC_PACKAGE_PATH next to the boot libraries.
set -eu

# Cabal 3.10 follows XDG paths. Pin the store so the package database stays put.
export CABAL_DIR=/opt/aoc-ghc/cabal
mkdir -p "$CABAL_DIR"

cd /tmp/aoc-packages

cabal update
cabal build \
    --disable-tests \
    --disable-benchmarks \
    --only-dependencies \
    all

db=$(find "$CABAL_DIR/store" -type d -name package.db)
lines=$(printf '%s\n' "$db" | grep -c .)
if [ "$lines" -ne 1 ]; then
    echo "expected one Cabal package database" >&2
    printf '%s\n' "$db" >&2
    exit 1
fi

# A trailing colon keeps the compiler's own package database.
export GHC_PACKAGE_PATH="${db}:"
printf 'export GHC_PACKAGE_PATH=%s:\n' "$db" > /etc/aoc-ghc.env

# A default environment would hide every boot library it does not list.
rm -rf /root/.ghc

ghc -O0 -outputdir /tmp/ghc-smoke -o /tmp/smoke /tmp/aoc-packages/smoke/Main.hs
ldd /tmp/smoke > /tmp/smoke.ldd || true
if grep -q 'not found' /tmp/smoke.ldd; then
    cat /tmp/smoke.ldd >&2
    echo "smoke binary is missing a shared library" >&2
    exit 1
fi
if ! /tmp/smoke > /tmp/smoke.out; then
    echo "smoke binary failed" >&2
    cat /tmp/smoke.out >&2 || true
    exit 1
fi
if ! head -n 1 /tmp/smoke.out | grep -qx '3' \
    || ! grep -qxF 'Just [5,6,-2]' /tmp/smoke.out \
    || ! tail -n 1 /tmp/smoke.out | grep -qxF '["ab","cd"]'; then
    echo "smoke output was unexpected" >&2
    cat /tmp/smoke.out >&2
    exit 1
fi

# ELFCLASS64 and EM_X86_64 (62) at offset 18.
set -- $(od -An -t u1 -N 20 /tmp/smoke)
# ${19} is the 19th byte. $19 would be $1 with a literal 9 appended.
if [ "$1" -ne 127 ] || [ "$2" -ne 69 ] || [ "$3" -ne 76 ] || [ "$4" -ne 70 ] \
    || [ "$5" -ne 2 ] || [ "${19}" -ne 62 ]; then
    echo "smoke binary is not an x86-64 ELF executable" >&2
    od -An -t x1 -N 20 /tmp/smoke >&2
    exit 1
fi
rm -rf /tmp/ghc-smoke /tmp/smoke /tmp/smoke.out
