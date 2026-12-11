#!/bin/sh
# pointfree 1.1.1.12 matches Debian's GHC 9.6 (base < 4.21).
# A throwaway home keeps its dependencies out of the solution package database.
set -eu

export HOME=/tmp/pointfree-home
mkdir -p "$HOME"
cabal update
cabal install "pointfree-1.1.1.12" \
    --install-method=copy \
    --installdir=/usr/local/bin \
    --overwrite-policy=always

if ldd /usr/local/bin/pointfree | grep -q 'not found'; then
    ldd /usr/local/bin/pointfree >&2
    echo "pointfree is missing a shared library" >&2
    exit 1
fi

printf '%s\n' 'f x = x + 1' | /usr/local/bin/pointfree --stdin >/tmp/pointfree-smoke.out
if ! grep -q 'f =' /tmp/pointfree-smoke.out; then
    cat /tmp/pointfree-smoke.out >&2
    exit 1
fi
rm -rf /tmp/pointfree-home /tmp/pointfree-smoke.out
