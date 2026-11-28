#!/bin/sh
# Fail unless every export of the public `Tadka` module is documented.
# Reads the coverage line that Haddock prints, e.g. "100% (134 / 134) in 'Tadka'".
set -eu
cd "$(dirname "$0")/.."
out=$(cabal haddock tadka --haddock-all 2>&1 || true)
line=$(printf '%s\n' "$out" | grep -E "[0-9]+% *\( *[0-9]+ */ *[0-9]+\) in 'Tadka'$" | tail -n 1 || true)
if [ -z "$line" ]; then
  printf '%s\n' "$out" | tail -n 20
  echo "check-haddock-coverage: could not find the coverage line for module Tadka" >&2
  exit 1
fi
echo "$line"
case "$line" in
  *"100%"*) echo "ok: every export of Tadka is documented" ;;
  *) printf '%s\n' "$out" | grep -A30 "Missing documentation" | head -40; echo "FAIL: undocumented exports in Tadka" >&2; exit 1 ;;
esac
