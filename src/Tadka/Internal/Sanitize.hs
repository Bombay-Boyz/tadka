{-# LANGUAGE OverloadedStrings #-}

-- | The one place that decides which characters may reach a terminal.
--
-- Everything @tadka@ prints that did not come from the library itself (source
-- text, file names, messages) passes through one of the functions here, so
-- that attacker-controlled text cannot inject terminal escape sequences or
-- reorder what a reader sees.
--
-- Two kinds of character are hostile:
--
-- * control characters (Unicode category Cc: the C0 and C1 ranges and DEL),
--   which include @ESC@ and the single-byte @CSI@ (U+009B) that start terminal
--   escape sequences;
-- * the bidirectional formatting characters (U+061C, U+200E, U+200F,
--   U+202A to U+202E, U+2066 to U+2069) behind the \"Trojan Source\" attack
--   (CVE-2021-42574), and the line and paragraph separators U+2028 and U+2029.
--
-- No compatibility guarantee.
module Tadka.Internal.Sanitize
  ( isHostile
  , neutraliseSourceChar
  , neutraliseSourceText
  , neutraliseLeafChar
  , escapeInline
  ) where

import           Data.Char (isControl)
import           Data.Text (Text)
import qualified Data.Text as T
import           Numeric   (showHex)

-- | Whether a character must never be written to a terminal as it is.
isHostile :: Char -> Bool
isHostile c =
     isControl c
  || c == '\x061C'
  || c == '\x200E' || c == '\x200F'
  || (c >= '\x202A' && c <= '\x202E')
  || (c >= '\x2066' && c <= '\x2069')
  || c == '\x2028' || c == '\x2029'

-- | Make one character of /source text/ safe to print. One for one: a hostile
-- character becomes U+FFFD and nothing else changes length, so character
-- indices (and therefore caret columns) never move. A tab is kept because it is
-- expanded later, by tab stop.
neutraliseSourceChar :: Char -> Char
neutraliseSourceChar c
  | c == '\t'   = c
  | isHostile c = '\xFFFD'
  | otherwise   = c

-- | 'neutraliseSourceChar' over a whole line.
neutraliseSourceText :: Text -> Text
neutraliseSourceText = T.map neutraliseSourceChar

-- | Make one character of a /message, label or help text/ safe to print.
-- Newlines and every hostile character become a space, so a text leaf is
-- always a single, inert line.
neutraliseLeafChar :: Char -> Char
neutraliseLeafChar c
  | c == '\n' || isHostile c = ' '
  | otherwise                = c

-- | Make single-line metadata (a file name) safe to print, visibly: every
-- hostile character, and tab, becomes @\<U+XXXX\>@. Not width preserving, and
-- not meant to be: nothing is aligned against a file name.
escapeInline :: Text -> Text
escapeInline = T.concatMap f
  where
    f c
      | isHostile c || c == '\t' =
          "<U+" <> T.justifyRight 4 '0' (T.toUpper (T.pack (showHex (fromEnum c) ""))) <> ">"
      | otherwise = T.singleton c
