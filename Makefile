# Convenience targets. Each test suite is independently runnable.

# Excluded from formatting: the generated width table (`check-width-table` guards
# it) and the documentation examples (including test/hello), which README and the tutorial quote
# verbatim and the `docs` suite compares character for character.
HS_SOURCES := $(shell git ls-files '*.hs' | grep -v -e '^src/Tadka/Internal/Width/Table.hs$$' -e '^test/docs/Examples/' -e '^test/hello/')


.PHONY: build test test-golden test-props test-interop test-docs check-generated check-compile-fail clean gen-width-table lint haddock check-width-table check-json-schema check-haddock-coverage check-tree check-test-modules lower-bounds coverage bench

build:
	cabal build all

test: test-golden test-props test-interop test-docs check-generated check-compile-fail check-tree check-test-modules

# Requires ormolu on PATH (`cabal install ormolu` or `ghcup install ormolu`).
# `format` rewrites files in place; `format-check` (used in CI) fails without
# modifying anything if any file isn't already formatted.
format:
	ormolu --mode inplace $(HS_SOURCES)

format-check:
	ormolu --mode check $(HS_SOURCES)

# HLint over the library code (CI runs the same command with HLint 3.10 and gates on it).
lint:
	hlint src interop tadka-highlight/src tools

haddock:
	cabal haddock tadka --haddock-all

check-haddock-coverage:
	sh tools/check-haddock-coverage.sh

# Library coverage by the golden, props and docs suites (needs hpc, ships with GHC).
coverage:
	sh tools/coverage.sh

# No build output, review artefacts, oversized files or process notes tracked.
check-tree:
	sh tools/check-tree-clean.sh

check-test-modules:
	sh tools/check-test-modules.sh

# The oldest allowed dependencies, in a build directory that git ignores
# (`dist-*/`); never commit it.
lower-bounds:
	cabal build all --prefer-oldest --enable-tests --builddir=dist-lower

check-width-table:
	runghc tools/gen-width-table.hs --check

check-json-schema:
	sh tools/check-json-schema.sh

bench:
	cabal bench source-scaling

test-golden:
	cabal test golden --test-show-details=direct

test-props:
	cabal test props --test-show-details=direct

# The examples in the README and tutorial, and the check that the documents match them.
test-docs:
	cabal test docs hello --test-show-details=direct

# Interop round-trip tests (megaparsec / attoparsec / GHC SrcSpan adapters).
test-interop:
	cabal test interop --test-show-details=direct

# Generated method bodies must be direct calls to shared functions.
check-generated:
	sh tools/check-generated.sh

# Each malformed deriveDiagnostic use must fail at compile time.
check-compile-fail:
	sh tools/check-compile-fail.sh

# Regenerate the Unicode width tables.
gen-width-table:
	runghc tools/gen-width-table.hs

clean:
	cabal clean
