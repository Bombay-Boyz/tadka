-- | One-directional adapter: GHC 'SrcSpan' → tadka 'Span'.
--
-- A plain function against the core span types; no core module depends on
-- this. Targets GHC 9.6.7 through 9.14.1 (see the @ghc@ bound in
-- @tadka.cabal@). Only 'GHC.Types.SrcLoc''s 'SrcSpan'/'RealSrcSpan' accessors
-- are used, which have been stable public GHC API across that whole range, so
-- no CPP is needed.
--
-- == Columns
--
-- GHC counts a column in /display/ units, not characters: a tab advances the
-- column to the next tab stop, a multiple of 8 plus one (so a tab at column 1
-- puts the next character at column 9), and every other character advances it
-- by one. This module follows that rule exactly ('ghcColumnToCharIndex').
-- Treating a GHC column as a character count shifts every label on a
-- tab-indented line, or rejects the span outright.
--
-- == Cost
--
-- 'spanFromSrcSpan' indexes the source on every call. A caller converting many
-- spans against one source (a compiler reporting thousands of findings in a
-- large file) should build a 'LineIndex' once with 'mkLineIndex' and use
-- 'spanFromSrcSpanIx': each conversion is then an array lookup
-- plus a walk over the one line.
--
-- No compatibility guarantee.
module Tadka.Interop.GHC
  ( SrcSpanConvError (..)
  , spanFromSrcSpan
  , offsetFromLineCol
    -- * Converting many spans against one source
  , LineIndex
  , mkLineIndex
  , spanFromSrcSpanIx
  , offsetFromLineColIx
    -- * GHC's column rule
  , ghcColumnToCharIndex
  ) where

import           Data.Bits        (shiftL, shiftR)
import           Data.Text        (Text)
import qualified Data.Text        as T
import           GHC.Types.SrcLoc (SrcSpan (..), srcSpanEndCol, srcSpanEndLine,
                                   srcSpanStartCol, srcSpanStartLine)

import           Tadka            (Span, mkSpan)
import           Tadka.Internal.LineIndex (LineIndex, lineStartOffset, lineTextRaw, mkLineIndex)

-- | Why a 'SrcSpan' could not be converted.
data SrcSpanConvError
  = UnhelpfulSrcSpan          -- ^ the span was an @UnhelpfulSpan@ (no real location)
  | LineColOutOfBounds Int Int -- ^ a 1-based (line, column) not present in the source
  | NegativeSpanLength        -- ^ end preceded start
  deriving (Eq, Show)

-- | The 0-based index of the character that GHC reports at the given 1-based
-- column of a line, following GHC's tab rule (a tab advances the column to the
-- next multiple of 8 plus one). The column one past the last character (the
-- end-of-line position GHC uses for the end of a span) maps to the line's
-- length. 'Nothing' when the column is not a character boundary: before the
-- line, past its end, or inside the width of a tab.
--
-- >>> ghcColumnToCharIndex "\tx = 1" 9
-- Just 1
-- >>> ghcColumnToCharIndex "\tx = 1" 2
-- Nothing
ghcColumnToCharIndex :: Text -> Int -> Maybe Int
ghcColumnToCharIndex line col = go 0 1 (T.unpack line)
  where
    go :: Int -> Int -> String -> Maybe Int
    go i c rest
      | c == col  = Just i
      | c >  col  = Nothing
      | otherwise = case rest of
          []        -> Nothing
          (ch : cs) -> go (i + 1) (advance c ch) cs

    -- GHC.Types.SrcLoc.advanceSrcLoc, for the column only.
    advance :: Int -> Char -> Int
    advance c '\t' = (((c - 1) `shiftR` 3) + 1) `shiftL` 3 + 1
    advance c _    = c + 1

-- | Convert a 1-based (line, column), in GHC's column units, into a 0-based
-- character offset, or 'Nothing' if the position is not in bounds. Costs one
-- pass over the source; use 'offsetFromLineColIx' to convert more than one
-- position against the same source.
offsetFromLineCol :: Text -> Int -> Int -> Maybe Int
offsetFromLineCol = offsetFromLineColIx . mkLineIndex

-- | 'offsetFromLineCol' against a prebuilt 'LineIndex': an array lookup and a
-- walk over the one line.
offsetFromLineColIx :: LineIndex -> Int -> Int -> Maybe Int
offsetFromLineColIx ix line col = do
  txt   <- lineTextRaw ix line
  start <- lineStartOffset ix line
  i     <- ghcColumnToCharIndex txt col
  pure (start + i)

-- | Convert a GHC 'SrcSpan' to a tadka 'Span', given the source text (needed to
-- turn GHC's 1-based line/column into a character offset and length).
--
-- The four-way case split below is exhaustive over which of the two
-- endpoints resolved: both, only the start, only the end, or neither. Each
-- arm names the specific endpoint at fault rather than defaulting to the
-- start, so 'LineColOutOfBounds' always describes the position that was
-- actually out of bounds.
spanFromSrcSpan :: Text -> SrcSpan -> Either SrcSpanConvError Span
spanFromSrcSpan src = spanFromSrcSpanIx (mkLineIndex src)

-- | 'spanFromSrcSpan' against a prebuilt 'LineIndex'.
spanFromSrcSpanIx :: LineIndex -> SrcSpan -> Either SrcSpanConvError Span
spanFromSrcSpanIx _  (UnhelpfulSpan _) = Left UnhelpfulSrcSpan
spanFromSrcSpanIx ix (RealSrcSpan rss _) =
  case (offsetFromLineColIx ix (srcSpanStartLine rss) (srcSpanStartCol rss),
        offsetFromLineColIx ix (srcSpanEndLine rss)   (srcSpanEndCol rss)) of
    (Nothing, _) -> Left (LineColOutOfBounds (srcSpanStartLine rss) (srcSpanStartCol rss))
    (_, Nothing) -> Left (LineColOutOfBounds (srcSpanEndLine rss)   (srcSpanEndCol rss))
    (Just s, Just e)
      | e >= s    -> mkSpanNonNegative s (e - s)
      | otherwise -> Left NegativeSpanLength

-- | 'mkSpan', specialised to a call site where both arguments are already
-- non-negative by construction (`max 0` is a no-op on them): 'mkSpan' can
-- only fail on a negative offset or a negative length, so with both clamped
-- here — not merely reasoned to be non-negative three functions away in
-- 'offsetFromLineCol' — its 'Left' case is unreachable by local inspection,
-- not by trusting a distant invariant. 'mkSpan' is still the one used, so a
-- future tightening of its validation is not silently bypassed here.
mkSpanNonNegative :: Int -> Int -> Either SrcSpanConvError Span
mkSpanNonNegative s len = either (const (Left NegativeSpanLength)) Right (mkSpan (max 0 s) (max 0 len))
