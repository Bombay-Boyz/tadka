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
7. **Tag** the merge commit, signed and annotated: `git tag -s -a vX.Y.Z.W -m
   "tadka X.Y.Z.W"`, then push the tag.
8. **Publish a candidate first:** `cabal sdist`, upload to Hackage as a
   candidate, check the rendered documentation, then publish.
9. **Publish `tadka-highlight`** after `tadka`, if it changed.

Never rewrite a published tag or history. A mistake is fixed by a new release.
