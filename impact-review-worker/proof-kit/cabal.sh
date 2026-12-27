#!/bin/sh
# Store hashes depend on the cabal version, so each GHC runs with the cabal that built its seeded store:
# 3.18 for a project pinning GHC 9.14, 3.14 for every other. With the wrong one, a build reuses almost nothing.
dir=$PWD
while [ ! -f "$dir/cabal.project" ] && [ "$dir" != / ]; do dir=$(dirname "$dir"); done
if grep -qsE '^[[:space:]]*with-compiler:[[:space:]]*ghc-9\.14' "$dir/cabal.project"; then exec /opt/cabal-3.18 "$@"; fi
exec /opt/cabal-3.14 "$@"
