#!/bin/sh
# Expression coverage of the library (src/) by the golden, props and docs suites.
#
# Uses GHC's -fhpc and the `hpc` tool directly instead of `cabal test
# --enable-coverage`, whose report step fails on some GHC/hpc combinations
# ("can not find <package>-inplace-<suite>/Main in ./.hpc").
#
#   sh tools/coverage.sh            # report and enforce the threshold
#   MIN_COVERAGE=80 sh tools/coverage.sh
#
# Writes coverage/ (HTML and a text summary). Fails if library expression
# coverage is below MIN_COVERAGE percent.
set -eu
cd "$(dirname "$0")/.."

MIN_COVERAGE="${MIN_COVERAGE:-60}"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT
rm -rf coverage && mkdir -p coverage

flags="-XGHC2021 -isrc -fhpc -hpcdir $work/mix -outputdir $work/obj"
export LANG=C.UTF-8 LC_ALL=C.UTF-8

ghc $flags -itest/props -o "$work/props"  test/props/Main.hs  >/dev/null
ghc $flags -itest/golden -o "$work/golden" test/golden/Main.hs >/dev/null
ghc $flags -itest/docs   -o "$work/docs"   test/docs/Main.hs   >/dev/null

# Each suite writes <name>.tix into the directory it runs in; run from the repo
# root (the golden and docs suites read fixtures by relative path).
for s in props golden docs; do
  "$work/$s" >"$work/$s.log" 2>&1 || { echo "suite $s failed:"; tail -20 "$work/$s.log"; exit 1; }
  mv "$s.tix" "$work/$s.tix"
done

# Every suite has its own `Main`; only the library modules are combined.
hpc sum --union --exclude=Main --output="$work/all.tix" "$work/props.tix" "$work/golden.tix" "$work/docs.tix" >/dev/null

# Only library modules count: every module under src/.
includes=""
for f in $(find src -name '*.hs'); do
  m=$(echo "$f" | sed -e 's#^src/##' -e 's#\.hs$##' -e 's#/#.#g')
  includes="$includes --include=$m"
done

hpc report "$work/all.tix" --hpcdir="$work/mix" --srcdir=. $includes | tee coverage/summary.txt
hpc markup "$work/all.tix" --hpcdir="$work/mix" --srcdir=. --destdir=coverage/html $includes >/dev/null

pct=$(sed -n 's/^ *\([0-9][0-9]*\)% expressions used.*/\1/p' coverage/summary.txt | head -1)
echo "library expression coverage: ${pct}% (minimum ${MIN_COVERAGE}%)"
[ "$pct" -ge "$MIN_COVERAGE" ] || { echo "coverage below threshold"; exit 1; }
