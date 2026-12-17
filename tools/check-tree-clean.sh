#!/bin/sh
# Fail if the tracked tree contains build output, review artefacts, oversized
# files or development-process notes. Run by CI (job `hygiene`) and `make check-tree`.
set -eu
cd "$(dirname "$0")/.."

status=0

bad=$(git ls-files | grep -E '^dist[^/]*/|[.](o|hi|dyn_o|dyn_hi|tix)$|^verify-report|[.](patch|orig|rej)$' || true)
if [ -n "$bad" ]; then
  echo "tracked build output or review artefacts:"
  echo "$bad" | head -10
  status=1
fi

big=$(git ls-files -z | xargs -0 du -k | awk '$1 > 2048 { print $2 " (" $1 " KB)" }')
if [ -n "$big" ]; then
  echo "tracked files over 2 MB:"
  echo "$big"
  status=1
fi

# Comments state invariants and reasons; project history belongs in CHANGELOG.md.
notes=$(git ls-files '*.hs' '*.cabal' | xargs grep -nEi 'post-v1|hallucinat|phase [0-9]+|remediation|this environment|the review this' || true)
if [ -n "$notes" ]; then
  echo "development-process notes in code comments:"
  echo "$notes" | head -10
  status=1
fi

[ "$status" -eq 0 ] && echo "ok: tracked tree is clean"
exit "$status"
