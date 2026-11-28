{-# OPTIONS_GHC -Wno-redundant-constraints #-}
-- The @Token s ~ Char@ constraints below are deliberate: they are not used by
-- the code, they restrict callers to streams whose offsets are code points.
-- GHC reports a constraint it does not need as redundant, so that warning is
-- off for this module.

-- | One-directional adapter: megaparsec parse-error positions → tadka 'Span'
-- . megaparsec carries a stream 'errorOffset' (a character
-- offset), the natural bridge to tadka's offset-based spans.
-- Minimum supported: @megaparsec >= 9.0@.
--
-- No compatibility guarantee.
module Tadka.Interop.Megaparsec
  ( spanFromError
  , spanFromBundle
  ) where

import           Data.List.NonEmpty    (NonEmpty (..))
import           Tadka                 (Span, SpanBuildError, mkSpan)
import           Text.Megaparsec       (Stream, Token)
import           Text.Megaparsec.Error (ParseError, ParseErrorBundle (..), errorOffset)

-- | A 'Span' of the given length at a megaparsec error's offset.
--
-- Megaparsec's 'errorOffset' counts /tokens/. For a stream whose token is a
-- 'Char' (@Text@ and @String@) that is the code-point offset @tadka@ uses, so
-- it can be used directly. For any other stream (a @ByteString@, whose tokens
-- are bytes, or a stream of lexemes) the offset is in another unit and would
-- silently point at the wrong place in the source text, so the type rejects it:
-- convert the offset yourself, against the text you will show.
spanFromError :: (Stream s, Token s ~ Char) => Int -> ParseError s e -> Either SpanBuildError Span
spanFromError len e = mkSpan (errorOffset e) len

-- | 'spanFromError' for the first error of a bundle, the one megaparsec itself
-- reports first. A bundle always has at least one error.
spanFromBundle :: (Stream s, Token s ~ Char) => Int -> ParseErrorBundle s e -> Either SpanBuildError Span
spanFromBundle len bundle = case bundleErrors bundle of
  e :| _ -> spanFromError len e
