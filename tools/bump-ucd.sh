#!/bin/sh
# Move the width table to a new Unicode Character Database release.
#
#   sh tools/bump-ucd.sh 17.0.0
#
# Needs network access to www.unicode.org, `curl`, `sha256sum` (or `shasum`) and
# `runghc`. It sets `ucdVersion` in tools/gen-width-table.hs, discards the cached
# source files and the recorded digests, downloads the new files, records their
# SHA-256 digests in tools/ucd-checksums.txt, regenerates Table.hs and checks
# that the regeneration is stable. Then review `git diff`, run `make test`, and
# commit the result. Check the version exists first: https://www.unicode.org/Public/
set -eu
cd "$(dirname "$0")/.."

v="${1:-}"
case "$v" in
  [0-9]*.[0-9]*.[0-9]*) ;;
  *) echo "usage: sh tools/bump-ucd.sh X.Y.Z   (for example 17.0.0)"; exit 2 ;;
esac

sed -i.bak -E "s/^ucdVersion = \"[0-9.]+\"/ucdVersion = \"$v\"/" tools/gen-width-table.hs
rm -f tools/gen-width-table.hs.bak
grep -q "^ucdVersion = \"$v\"" tools/gen-width-table.hs || { echo "could not set ucdVersion"; exit 1; }

rm -rf tools/.ucd-cache tools/ucd-checksums.txt
runghc tools/gen-width-table.hs --record
runghc tools/gen-width-table.hs
runghc tools/gen-width-table.hs --check

git diff --stat
echo "UCD $v recorded and Table.hs regenerated. Review the diff, run 'make test', then commit."
