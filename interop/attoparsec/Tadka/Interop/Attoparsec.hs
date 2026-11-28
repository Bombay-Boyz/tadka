-- | One-directional adapter: attoparsec failure positions → tadka
-- 'Offset'\/'Span'. attoparsec is position-agnostic (it reports
-- no line/column), so position is recovered as the number of characters
-- consumed before the failure: @length original - length remaining@.
-- Minimum supported: @attoparsec >= 0.14@.
--
-- No compatibility guarantee.
module Tadka.Interop.Attoparsec
  ( consumedOffset
  , consumedOffsetWith
  , spanFromConsumed
  ) where

import           Data.Text (Text)
import qualified Data.Text as T

import           Tadka     (Span, SpanBuildError, mkSpan)

-- | Characters consumed before a failure, given the original input and the
-- unconsumed remainder (from an attoparsec @Fail@\/@Done@ result).
consumedOffset :: Text -> Text -> Int
consumedOffset orig = consumedOffsetWith (T.length orig)

-- | 'consumedOffset' given the length of the original input already, so that
-- converting many failures against one input does not measure it each time.
-- Still proportional to the length of @remaining@, which is all that is
-- available: attoparsec reports the unconsumed suffix, not an offset.
--
-- Only for @Data.Attoparsec.Text@. The ByteString parser's unconsumed input is
-- measured in bytes, which is not a code-point offset into a text.
consumedOffsetWith :: Int -> Text -> Int
consumedOffsetWith origLength remaining = origLength - T.length remaining

-- | A 'Span' of the given length at the consumed offset.
spanFromConsumed :: Text -> Text -> Int -> Either SpanBuildError Span
spanFromConsumed orig remaining = mkSpan (consumedOffset orig remaining)
