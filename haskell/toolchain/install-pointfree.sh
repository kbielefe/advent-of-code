#!/bin/sh
# Native pointfree binary. The wasm compiler cannot build it: the package
# needs Template Haskell and a base older than GHC 9.14.
# Debian trixie's GHC 9.6 matches pointfree 1.1.1.12 (base < 4.21).
set -eu

apt-get update
apt-get install -y --no-install-recommends ghc cabal-install

cabal update
cabal install "pointfree-1.1.1.12" \
    --install-method=copy \
    --installdir=/usr/local/bin \
    --overwrite-policy=always

# The compiler is only here to build that binary. GHC's runtime links
# libnuma, so that library stays after the compiler is removed.
apt-get purge -y ghc cabal-install
apt-get autoremove -y --purge
apt-get install -y --no-install-recommends libnuma1
rm -rf /root/.cabal /root/.ghc /var/lib/apt/lists/*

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
rm -f /tmp/pointfree-smoke.out
