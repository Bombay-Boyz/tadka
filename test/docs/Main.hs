{-# LANGUAGE OverloadedStrings #-}

-- | Runs every documented example and checks its output.
--
-- > cabal test docs                      -- check the examples
-- > cabal run test:docs -- --print       -- print their real output
--
-- The documentation quotes the output of @--print@, never output typed by hand.
module Main (main) where

import Control.Monad (unless)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import DocCheck (checkDocs)
import Example
import Examples.AdHoc qualified
import Examples.Chain qualified
import Examples.Configure qualified
import Examples.CustomSource qualified
import Examples.Derive qualified
import Examples.Family qualified
import Examples.Formats qualified
import Examples.Highlight qualified
import Examples.Labels qualified
import Examples.MultiFile qualified
import Examples.Quickstart qualified
import Examples.ViaGeneric qualified
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.IO (hSetEncoding, stdout)

examples :: [Example]
examples =
  [Examples.Quickstart.example]
    ++ [Examples.Derive.example]
    ++ [Examples.ViaGeneric.example]
    ++ Examples.Labels.examples
    ++ Examples.Chain.examples
    ++ [Examples.MultiFile.example]
    ++ Examples.Family.examples
    ++ [Examples.CustomSource.example]
    ++ [Examples.AdHoc.example]
    ++ [Examples.Highlight.example]
    ++ Examples.Formats.examples
    ++ [Examples.Configure.example]

main :: IO ()
main = do
  setLocaleEncoding utf8
  hSetEncoding stdout utf8
  args <- getArgs
  if "--print" `elem` args then mapM_ printOne examples else check
  where
    printOne ex = do
      putStrLn ("===== " ++ exName ex ++ " =====")
      out <- exRun ex
      TIO.putStrLn out
      putStrLn ""

    check = do
      outputs <- mapM (\ex -> (,) ex <$> exRun ex) examples
      results <- mapM checkOne outputs
      docsOk <- checkDocs outputs
      unless (and results && docsOk) exitFailure
      putStrLn "every example runs, and the documentation matches them"

    checkOne (ex, out) = do
      let missing = [frag | frag <- exMustContain ex, not (frag `T.isInfixOf` out)]
      if null missing
        then putStrLn ("ok   " ++ exName ex) >> pure True
        else do
          putStrLn ("FAIL " ++ exName ex ++ ": output lacks " ++ show missing)
          TIO.putStrLn out
          pure False
