{-# LANGUAGE OverloadedStrings #-}

-- | Scaling benchmark and regression gate for the source model and the
-- graphical renderer.
--
-- A diagnostics library is fed large inputs: a compiler reports thousands of
-- findings against one big file, a language server re-renders on every
-- keystroke. The cost of reporting must not grow with the size of the source
-- for each label. This benchmark renders one diagnostic with 1, 50 and 1,000
-- labels against sources of increasing size and fails if a case exceeds its
-- budget, or if the cost per label grows with the size of the source.
--
-- The budgets are deliberately loose (several times what a healthy build
-- needs on a CI runner): they exist to catch an accidental return to a
-- per-label scan of the whole source, which costs seconds, not to measure
-- milliseconds. It uses only @base@ and @tadka@, so it adds no dependency.
--
-- Run: @cabal bench@. Add @--benchmark-options=--quiet@ to print only failures.
module Main (main) where

import           Control.Exception         (evaluate)
import           Control.Monad             (forM, unless)
import           Data.List.NonEmpty        (NonEmpty (..))
import qualified Data.Text                 as T
import           GHC.Clock                 (getMonotonicTime)
import           Prettyprinter             (pretty)
import           System.Environment        (getArgs)
import           System.Exit               (exitFailure)
import           System.IO                 (Handle, stderr)
import           Text.Printf               (printf)

import           Tadka

-- | One generated line: constant width, so offsets are plain arithmetic.
lineText :: Int -> T.Text
lineText i = T.pack (printf "let value%07d = compute %07d in value + 1" i i)

lineWidth :: Int
lineWidth = T.length (lineText 0) + 1   -- plus the newline

data Big = Big NamedSource [Labeled Span]

instance Diagnostic Big where
  message _ = pretty ("benchmark diagnostic" :: T.Text)
  context (Big src ls) = case ls of
    []       -> NoContext
    (l : rs) -> mkContextDegrading src (l :| rs)

-- | A source of @n@ lines and @k@ labels spread evenly through it.
mkCase :: Int -> Int -> Big
mkCase n k = Big src labels
  where
    src    = either (error . show) id
               (mkNamedSource "bench.hs" (T.unlines (map lineText [1 .. n])))
    labels = [ Labeled (either (error . show) id (mkSpan (line * lineWidth + 4) 5))
                       (if j == 0 then Primary else Secondary)
                       (Just (pretty ("label" :: T.Text)))
             | j <- [0 .. k - 1]
             , let line = (j * n) `div` k ]

-- | Wall-clock seconds to build the source and render the report once.
timeCase :: Int -> Int -> IO Double
timeCase n k = do
  t0 <- getMonotonicTime
  let d = mkCase n k
      cfg = withColorMode ColorNever . withUnicodeMode UnicodeAlways
          . withTarget TGraphical . withContextLines 1 $ defaultConfig
  out <- renderDiagnosticTo stderrHandle cfg d
  _ <- evaluate (T.length out)
  t1 <- getMonotonicTime
  pure (t1 - t0)
  where stderrHandle = stderrOrStdout

stderrOrStdout :: Handle
stderrOrStdout = stderr

-- | (source lines, labels, budget in seconds)
cases :: [(Int, Int, Double)]
cases =
  [ (20000,   2,  2.0)
  , (80000,   2,  4.0)
  , (400000,  2,  8.0)
  , (400000, 50,  8.0)
  , (800000, 1000, 20.0)
  ]

main :: IO ()
main = do
  args <- getArgs
  let quiet = "--quiet" `elem` args
  results <- forM cases $ \(n, k, budget) -> do
    secs <- timeCase n k
    let ok = secs <= budget
    unless (quiet && ok) $
      printf "%s  %7d lines  %5d labels  %7.3f s  (budget %.1f s)\n"
        (if ok then "ok  " else "FAIL" :: String) n k secs budget
    pure (ok, (n, k, secs))
  -- Per-label cost must not grow with the size of the source: the same two
  -- labels on a 20x larger source may cost more to build, but not 20x more per
  -- label once the index exists. Compare the 2-label cases at 20k and 400k lines:
  -- the work is linear in the source (one pass to index it), so a 20x larger
  -- source may cost at most about 40x, never the 400x of a per-label scan.
  let secsFor n k = case [ s | (_, (n', k', s)) <- results, n' == n, k' == k ] of
                      (s : _) -> s
                      []      -> 0
      small = max 0.001 (secsFor 20000 2)
      big   = secsFor 400000 2
      ratioOk = big / small <= 80
  unless (quiet && ratioOk) $
    printf "%s  20x larger source costs %.1fx (limit 80x)\n"
      (if ratioOk then "ok  " else "FAIL" :: String) (big / small)
  unless (all fst results && ratioOk) exitFailure
