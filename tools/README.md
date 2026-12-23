# tools/

Developer tooling that is **not** part of the published package.

- `gen-width-table.hs` — regenerates `Tadka.Internal.Width`'s data table from a
  pinned Unicode Character Database snapshot, verifying each download against the
  SHA-256 digests in `ucd-checksums.txt`. Run: `runghc tools/gen-width-table.hs`;
  add `--check` to fail if the committed table differs from a regeneration, or
  `--record` to (re)write the digests after bumping the Unicode version.
- `check-generated.sh` — discipline check: greps the `generated-parseerror`
  golden fixture for anything that isn't a single function application,
  confirming every `deriveDiagnostic`-generated method body is a direct call
  to a shared function rather than inline logic. Run: `sh tools/check-generated.sh`.
  Wired into `make test` and CI.
- `check-compile-fail.sh` — confirms each malformed `deriveDiagnostic` use
  under `test/compile-fail/` fails to compile with the expected error message
  at the splice site, rather than compiling or failing for the wrong reason.
  Run: `sh tools/check-compile-fail.sh`. Wired into `make test` and CI.
- `check-json-schema.sh` — validates the JSON golden fixtures against
  `schema/diagnostic.schema.json` (needs `python3` and the `jsonschema` package; in a virtual environment if your
  system Python refuses `pip install`, see the comment at the top of the script).
  Run: `sh tools/check-json-schema.sh`.
- `check-haddock-coverage.sh` — fails unless every export of the public `Tadka`
  module is documented. Run: `sh tools/check-haddock-coverage.sh`.
- `test-all-ghc.sh` — builds and tests under every supported GHC with `ghcup`.
- `unused-top-level.py` — a rough dead-code finder (a text scan; use `weeder` or
  HPC coverage for a precise answer).
- `check-tree-clean.sh` — fails if the tracked tree contains build output
  (`dist-*/`, object and interface files), review artefacts (`*.patch`,
  `verify-report*`), files over 2 MB, or development-process notes in code
  comments. Run: `sh tools/check-tree-clean.sh` (`make check-tree`). CI job `hygiene`.
- `check-test-modules.sh` — fails if a property-test module is missing from
  `tadka.cabal` or, when it defines a test group, from `test/props/Main.hs`.
  Run: `sh tools/check-test-modules.sh` (`make check-test-modules`).
- `coverage.sh` — expression coverage of `src/` by the golden, props and docs
  suites, using GHC's `-fhpc` and `hpc` directly (cabal's own coverage report
  fails on some GHC/hpc combinations). Writes `coverage/`; fails below
  `MIN_COVERAGE` (default 90). Excludes the Template Haskell module (it runs in the
  compiler, which `hpc` cannot see) and the generated width table; see the script. Run: `sh tools/coverage.sh` (`make coverage`).
- `bump-ucd.sh` — moves the width table to a new Unicode release:
  `sh tools/bump-ucd.sh 17.0.0`. Needs network access to unicode.org.

