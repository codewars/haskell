#!/bin/sh
set -eu
[ "$(ghc --numeric-version)" = 9.14.1 ]
test -x /opt/cabal/bin/hspec-discover
probe=$(mktemp -d)
trap 'rm -rf "$probe"' EXIT
mkdir -p "$probe/test" "$probe/src" "$probe/build"
cp /workspace/test/Main.hs /workspace/test/Spec.hs "$probe/test/"
cp /opt/haskell/smoke/PackagesSpec.hs "$probe/test/"
cd "$probe"
ghc -XGHC2021 -O -j2 +RTS -A128m -n2m -RTS --make -v0 -outputdir build -isrc:test test/Main.hs -o tests
./tests > package-results.txt
grep -q '<PASSED::>' package-results.txt
! grep -Eq '<(FAILED|ERROR)::>' package-results.txt
cat package-results.txt
