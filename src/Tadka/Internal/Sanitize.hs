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
--   (CVE-2021-42574), the line and paragraph separators U+2028 and U+2029,
--   and the characters that display as nothing at all and so let a line say
--   something other than what it appears to say: the zero-width space U+200B
--   and the word joiner and invisible operators U+2060 to U+2064.
--
-- Some invisible characters are deliberately /not/ hostile, because ordinary
-- text needs them: the zero-width joiner and non-joiner (U+200D, U+200C: emoji
-- sequences, Indic and Arabic scripts), the Unicode tag characters (U+E0020 to
-- U+E007F: the flags of England, Scotland and Wales are tag sequences), the
-- soft hyphen, the Arabic number signs, and the byte-order mark U+FEFF, which
-- many files carry as their first character.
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
  || c == '\x200B'
  || (c >= '\x2060' && c <= '\x2064')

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
