#!/bin/sh
# Build the download CLI with Debian's GHC inside Podman.
# Puzzle code uses the image from haskell/toolchain. This CLI is a separate program.
set -eu
root=$(CDPATH= cd "$(dirname "$0")/../.." && pwd)
mkdir -p "$root/haskell/cli/.cabal" "$root/haskell/cli/bin"

podman run --rm \
    -v "$root:/work:Z" \
    -v "$root/haskell/cli/.cabal:/root/.cabal:Z" \
    -w /work/haskell/cli \
    docker.io/library/debian:trixie-slim \
    bash -lc '
        set -eu
        apt-get update
        apt-get install -y --no-install-recommends ghc cabal-install libsqlite3-dev zlib1g-dev pkg-config ca-certificates
        cabal update
        cabal test --test-show-details=direct
        cabal install --installdir=/work/haskell/cli/bin --overwrite-policy=always --install-method=copy
    '

test -x "$root/haskell/cli/bin/aoc"
echo "$root/haskell/cli/bin/aoc"
