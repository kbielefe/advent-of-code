#!/bin/sh
# podman build of the pinned GHC wasm image.
set -eu
cd "$(dirname "$0")"
rev=$(awk 'NR==1 { print; exit }' REVISION)
exec podman build \
    -t "localhost/aoc-ghc-wasm:$rev" \
    -f Containerfile \
    .
