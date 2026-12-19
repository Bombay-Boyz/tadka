# Releasing

A release is a tagged commit that CI has passed and whose source distribution
builds and tests on its own. Follow the steps in order.

1. **Decide the version** by the
   [PVP](https://pvp.haskell.org/). A removed or changed export, a new
   constructor on an exported type, or a changed JSON key is a major bump
   (the first two components); an addition is minor (the third); a fix is the
   fourth.
2. **Update the changelog.** Move the entries under the new version heading,
   with the date. Breaking changes come first.
3. **Bump the version** in `tadka.cabal`, and the `tadka` bound in
   `tadka-highlight/tadka-highlight.cabal`.
4. **Regenerate generated files** if the Unicode version moved:
   `runghc tools/gen-width-table.hs --record`, review the diff, commit
   `tools/ucd-checksums.txt` and `Table.hs`.
5. **Check locally:** `make lint haddock check-json-schema test bench`.
6. **Open a pull request.** Every CI job must be green: the GHC matrix, lint,
   Haddock, `package` (the source distribution builds and tests from the
   unpacked tarball), and the macOS job. Promote `format`, `lower-bounds` and
   Windows from reporting to blocking once they have been green.
7. **Tag** the merge commit, annotated: `git tag -a vX.Y.Z.W -m
   "tadka X.Y.Z.W"`, then push the tag.
8. **Publish a candidate first:** `cabal sdist`, upload to Hackage as a
   candidate, check the rendered documentation, then publish.
9. **Publish `tadka-highlight`** after `tadka`, if it changed.

Never rewrite a published tag or history. A mistake is fixed by a new release.

## Tags and history

- Tag exactly the commit that CI passed and that the source distribution was
  built from. Do not tag a later commit, and do not create a second tag for the
  same version.
- Versions are four-component PVP versions (`A.B.C.D`); a tag is `vA.B.C.D`.
- Build output never enters the tree. Lower-bounds and other scratch builds use
  a directory matching `dist-*/`, which `.gitignore` covers; CI job `hygiene`
  fails the build if such files are tracked.
- Before pushing a release tag, run `make check-tree`.

## CI jobs that do not block yet

- `lower-bounds` builds and tests with the oldest allowed dependencies. It reports without blocking until it has been green once on `main`; then delete its `continue-on-error: true` line.
- The Windows platform job is experimental (`experimental: true` in the matrix); promote it the same way.

`coverage` (`tools/coverage.sh`, minimum 60%) and `format` already block.

## Unicode data

Move the width table to a new Unicode release with `sh tools/bump-ucd.sh X.Y.Z`, review the diff of `Table.hs` and `tools/ucd-checksums.txt`, run `make test`, and commit.

