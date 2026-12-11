#!/bin/sh
# Put the pinned Hackage libraries on GHC's package path, then run the command.
set -eu
. /etc/aoc-ghc.env
exec "$@"
