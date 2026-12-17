#!/bin/sh
# Fail if a property-test module exists but is not both listed in tadka.cabal
# (test-suite props: other-modules) and, if it defines a test group, imported by
# test/props/Main.hs. The two hand-kept lists cannot silently drift from the
# directory.
set -eu
cd "$(dirname "$0")/.."

status=0
for f in test/props/*.hs; do
  m=$(basename "$f" .hs)
  [ "$m" = Main ] && continue
  grep -Eq "^[[:space:]]+(other-modules:[[:space:]]+)?$m\$" tadka.cabal \
    || { echo "$m: not listed in tadka.cabal"; status=1; }
  # A module that defines a test group must be run by Main; helpers need not be.
  if grep -Eq '^group ::' "$f"; then
    grep -Eq "^import[[:space:]]+(qualified[[:space:]]+)?$m([[:space:]]|\$)" test/props/Main.hs \
      || { echo "$m: defines a group but is not imported by test/props/Main.hs"; status=1; }
  fi
done
[ "$status" -eq 0 ] && echo "ok: every property-test module is registered"
exit "$status"
