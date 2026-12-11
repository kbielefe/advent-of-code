#!/bin/sh
# podman build of the Debian x86-64 GHC image.
set -eu
cd "$(dirname "$0")"
ver=$(awk 'NR==1 { print; exit }' VERSION)
exec podman build \
    --platform linux/amd64 \
    --build-arg "GHC_VERSION=$ver" \
    -t "localhost/aoc-ghc:$ver" \
    -f Containerfile \
    .
