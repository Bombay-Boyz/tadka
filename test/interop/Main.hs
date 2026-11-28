{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Round-trip interop tests: for each supported library, construct a known
-- failure position, convert it, resolve against the same source, and confirm
-- the line/column matches what the library itself reports (attoparsec, which
-- reports no line/column, is checked on consumed-offset instead).
module Main (main) where

import           Control.Monad             (unless)
import           Data.Text                 (Text)
import           Data.Void                 (Void)
import           System.Exit               (exitFailure)

import qualified Data.Attoparsec.Text      as A
import qualified GHC.Data.Strict            as Strict
import           GHC.Data.FastString        (fsLit)
import           GHC.Types.SrcLoc          (SrcSpan (..), advanceSrcLoc, mkRealSrcLoc,
                                            mkRealSrcSpan, srcLocCol, srcSpanEndCol,
                                            srcSpanEndLine, srcSpanStartCol,
                                            srcSpanStartLine)
import qualified Data.List.NonEmpty         as NE
import           Text.Megaparsec           (Parsec, attachSourcePos, bundleErrors,
                                            bundlePosState, runParser)
import           Text.Megaparsec.Char      (char, string)
import           Text.Megaparsec.Error     (errorOffset)
import           Text.Megaparsec.Pos       (sourceColumn, sourceLine, unPos)

import           Tadka
import           Tadka.Interop.Attoparsec  (consumedOffset)
import qualified Data.Text                  as T
import           Tadka.Interop.GHC         (SrcSpanConvError (..), ghcColumnToCharIndex,
                                            mkLineIndex, offsetFromLineCol,
                                            offsetFromLineColIx, spanFromSrcSpan,
                                            spanFromSrcSpanIx)
import           Tadka.Interop.Megaparsec  (spanFromBundle, spanFromError)

rightOrErr :: Show a => Either a b -> b
rightOrErr = either (error . show) id

resolveAt :: NamedSource -> Span -> (Int, Int)
resolveAt ns sp =
  let rs = rightOrErr (resolveSpan ns sp)
      lc = resolvedStart rs
  in (lcLine lc, lcColumn lc)

-- === GHC ===================================================================
ghcCheck :: (String, Bool)
ghcCheck =
  let src = "aaaa\nbbbbbb\ncccc\n"
      ns  = rightOrErr (mkNamedSource "f.hs" src)
      rss = mkRealSrcSpan (mkRealSrcLoc (fsLit "f.hs") 2 3) (mkRealSrcLoc (fsLit "f.hs") 2 6)
      ss  = RealSrcSpan rss Strict.Nothing
      sp  = rightOrErr (spanFromSrcSpan src ss)
      mine = resolveAt ns sp
      ghc  = (srcSpanStartLine rss, srcSpanStartCol rss)
  in ("ghc SrcSpan line/col round-trips", mine == ghc && mine == (2, 3))

-- A span whose start resolves but whose end is out of bounds must name the
-- END position in the error, not fall back to reporting the start.
ghcEndAttributionCheck :: (String, Bool)
ghcEndAttributionCheck =
  let src = "aaaa\nbbbbbb\ncccc\n"
      rss = mkRealSrcSpan (mkRealSrcLoc (fsLit "f.hs") 2 3) (mkRealSrcLoc (fsLit "f.hs") 99 1)
      ss  = RealSrcSpan rss Strict.Nothing
  in ( "ghc SrcSpan out-of-bounds end is attributed to the end, not the start"
     , spanFromSrcSpan src ss == Left (LineColOutOfBounds (srcSpanEndLine rss) (srcSpanEndCol rss))
     )

-- GHC advances a tab to the next tab stop (a multiple of 8, plus one), so for
-- the source "\tx = 1" the identifier @x@ is at GHC column 9, not 2.
ghcTabCheck :: (String, Bool)
ghcTabCheck =
  let src = "\tx = 1\n"
      rss = mkRealSrcSpan (mkRealSrcLoc (fsLit "f.hs") 1 9) (mkRealSrcLoc (fsLit "f.hs") 1 10)
      ss  = RealSrcSpan rss Strict.Nothing
      ns  = rightOrErr (mkNamedSource "f.hs" src)
  in ( "ghc SrcSpan on a tab-indented line resolves to the right character"
     , case spanFromSrcSpan src ss of
         Right sp -> resolveAt ns sp == (1, 2)
         Left _   -> False
     )

ghcTabColumnCheck :: (String, Bool)
ghcTabColumnCheck =
  ( "ghc column inside a tab is not a character boundary"
  , ghcColumnToCharIndex "\tx = 1" 1 == Just 0
      && ghcColumnToCharIndex "\tx = 1" 2 == Nothing
      && ghcColumnToCharIndex "\tx = 1" 8 == Nothing
      && ghcColumnToCharIndex "\tx = 1" 9 == Just 1
      && ghcColumnToCharIndex "ab\tc" 3 == Just 2
      && ghcColumnToCharIndex "ab\tc" 9 == Just 3
      && ghcColumnToCharIndex "abc" 4 == Just 3      -- one past the end
      && ghcColumnToCharIndex "abc" 5 == Nothing
      && ghcColumnToCharIndex "abc" 0 == Nothing
  )

-- Exhaustive over every line of up to six characters drawn from tab, letter and
-- space: the column GHC itself computes with 'advanceSrcLoc' after consuming
-- the first i characters must map back to exactly i.
ghcColumnRoundTrip :: (String, Bool)
ghcColumnRoundTrip =
  ( "ghc advanceSrcLoc columns map back to character indices (exhaustive, <= 6 chars)"
  , all ok (concatMap linesOfLen [0 .. 6])
  )
  where
    linesOfLen :: Int -> [String]
    linesOfLen 0 = [""]
    linesOfLen n = [ c : cs | c <- "\ta ", cs <- linesOfLen (n - 1) ]
    ok line =
      let locs = scanl advanceSrcLoc (mkRealSrcLoc (fsLit "f.hs") 1 1) line
      in and [ ghcColumnToCharIndex (T.pack line) (srcLocCol loc) == Just i
             | (i, loc) <- zip [0 ..] locs ]

-- The indexed converter agrees with the one-shot one, and a multi-line source
-- with tabs gives the right offsets for a span that crosses lines.
ghcIndexCheck :: (String, Bool)
ghcIndexCheck =
  let src = "a\n\tbc\n  \td\n"
      ix  = mkLineIndex src
      pos = [ (l, c) | l <- [0 .. 5], c <- [0 .. 20] ]
      rss = mkRealSrcSpan (mkRealSrcLoc (fsLit "f.hs") 2 9) (mkRealSrcLoc (fsLit "f.hs") 3 10)
      ss  = RealSrcSpan rss Strict.Nothing
  in ( "ghc line index agrees with the one-shot conversion"
     , and [ offsetFromLineColIx ix l c == offsetFromLineCol src l c | (l, c) <- pos ]
         && offsetFromLineCol src 2 9 == Just 3            -- 'b'
         && offsetFromLineCol src 3 9 == Just 9            -- 'd' after two spaces and a tab
         && spanFromSrcSpanIx ix ss == spanFromSrcSpan src ss
         && either (const False) (const True) (spanFromSrcSpanIx ix ss)
     )

-- === megaparsec ============================================================
type P = Parsec Void Text

megaCheck :: (String, Bool)
megaCheck =
  let src   = "abc\ndef"
      ns    = rightOrErr (mkNamedSource "f.hs" src)
      p     = string "abc" *> char '\n' *> string "xyz" :: P Text
  in case runParser p "f.hs" src of
       Right _     -> ("megaparsec offset line/col round-trips", False)
       Left bundle ->
         let err        = NE.head (bundleErrors bundle)
             (withPos,_) = attachSourcePos errorOffset (bundleErrors bundle) (bundlePosState bundle)
             sp'         = snd (NE.head withPos)
             mega        = (unPos (sourceLine sp'), unPos (sourceColumn sp'))
             sp          = rightOrErr (spanFromError 0 err)
             mine        = resolveAt ns sp
         in ("megaparsec offset line/col round-trips", mine == mega && mine == (2, 1))

-- Megaparsec counts tokens, which for Text are code points: a multi-byte
-- character before the error must not shift it.
megaUnicodeCheck :: (String, Bool)
megaUnicodeCheck =
  let src = "日本\n🙂x"
      ns  = rightOrErr (mkNamedSource "f.hs" src)
      p   = string "日本" *> char '\n' *> string "🙂y" :: P Text
  in case runParser p "f.hs" src of
       Right _     -> ("megaparsec offsets are code points, not bytes", False)
       Left bundle ->
         let sp = rightOrErr (spanFromBundle 1 bundle)
         in ("megaparsec offsets are code points, not bytes", resolveAt ns sp == (2, 1))

-- === attoparsec ============================================================
attoCheck :: (String, Bool)
attoCheck =
  let src = "hello\nworld"
      ns  = rightOrErr (mkNamedSource "f.hs" src)
      p   = A.string "hello" *> A.char '\n' *> A.string "xxx"
      res = A.feed (A.parse p src) ""
  in case res of
       A.Fail remaining _ _ ->
         let off  = consumedOffset src remaining
             sp   = rightOrErr (mkSpan off 0)
             mine = resolveAt ns sp
         in ("attoparsec consumed offset resolves", off == 6 && mine == (2, 1))
       _ -> ("attoparsec consumed offset resolves", False)

main :: IO ()
main = do
  let checks = [ghcCheck, ghcEndAttributionCheck, ghcTabCheck, ghcTabColumnCheck, ghcColumnRoundTrip, ghcIndexCheck, megaCheck, megaUnicodeCheck, attoCheck]
  results <- mapM report checks
  unless (and results) exitFailure
  where
    report (name, ok) = do
      putStrLn ((if ok then "  ok   " else "  FAIL ") <> name)
      pure ok
