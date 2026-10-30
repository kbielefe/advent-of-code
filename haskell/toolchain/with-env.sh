#!/bin/sh
# Source the ghc-wasm-meta env, then run the compile command.
set -eu
. /opt/ghc-wasm/env
exec "$@"
