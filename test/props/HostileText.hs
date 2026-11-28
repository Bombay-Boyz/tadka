{-# LANGUAGE OverloadedStrings #-}

-- | Attacker-controlled text must not reach a terminal as an escape sequence.
--
-- Every renderer that writes to a terminal is run over hostile source names
-- (a POSIX file name may contain any byte except @/@ and NUL), and the output
-- is checked for the characters that start an escape sequence or reorder text.
module HostileText (group) where

import           Data.Char                  (isControl)
import           Data.List.NonEmpty         (NonEmpty (..))
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import           Prettyprinter              (pretty)

import           Hedgehog
import qualified Hedgehog.Gen               as Gen
import qualified Hedgehog.Range             as Range

import           RenderUtil                 (plainConfig, renderG, renderN, rightOrErr)
import           Tadka
import           Tadka.Internal.Sanitize    (escapeInline, isHostile, neutraliseSourceChar)

group :: Group
group = Group "hostile text"
  [ ("no escape or bidi character survives in a source name (graphical, narratable)", prop_nameSafe)
  , ("a source name is escaped visibly, not dropped",                                   prop_nameVisible)
  , ("escapeInline output contains no hostile character",                               prop_escapeInlineClean)
  , ("neutraliseSourceChar is one-for-one and keeps tabs",                              prop_neutraliseOneForOne)
  ]

-- | Characters that start a terminal escape sequence, reorder displayed text, or
-- break a line: ESC, the single-byte CSI, bidi controls, line/paragraph separators.
hostileChars :: [Char]
hostileChars =
  [ '\ESC', '\x9b', '\x9d', '\BEL', '\NUL', '\DEL', '\r', '\t'
  , '\x061C', '\x200E', '\x200F'
  , '\x202A', '\x202B', '\x202C', '\x202D', '\x202E'
  , '\x2066', '\x2067', '\x2068', '\x2069'
  , '\x2028', '\x2029'
  ]

-- | Text biased toward the characters above, mixed with ordinary ones.
genHostile :: Range Int -> Gen Text
genHostile r = Gen.text r (Gen.frequency
  [ (4, Gen.element hostileChars)
  , (3, Gen.alphaNum)
  , (1, Gen.unicode)
  ])

-- | Nothing in the output may start an escape sequence or reorder text. A
-- newline is legitimate (the report is several lines); everything else that
-- 'isHostile' is not.
leaks :: Text -> Bool
leaks = T.any (\c -> isHostile c && c /= '\n')

data Demo = Demo Text NamedSource

instance Diagnostic Demo where
  message (Demo m _) = pretty m
  context (Demo _ src) =
    mkContextDegrading src (Labeled (rightOrErr (mkSpan 0 1)) Primary (Just "here") :| [])

mkDemo :: Text -> Text -> Demo
mkDemo name txt = Demo "problem" (rightOrErr (mkNamedSource name txt))

prop_nameSafe :: Property
prop_nameSafe = withTests 300 . property $ do
  name <- forAll (T.cons 'f' <$> genHostile (Range.linear 0 12))
  let d = mkDemo name "abc\n"
  assert (not (leaks (renderG plainConfig d)))
  assert (not (leaks (renderN plainConfig d)))

prop_nameVisible :: Property
prop_nameVisible = withTests 1 . property $ do
  let d = mkDemo "evil\ESC]0;PWNED\BEL.hs" "abc\n"
  assert ("evil<U+001B>]0;PWNED<U+0007>.hs" `T.isInfixOf` renderG plainConfig d)
  assert ("evil<U+001B>]0;PWNED<U+0007>.hs" `T.isInfixOf` renderN plainConfig d)

prop_escapeInlineClean :: Property
prop_escapeInlineClean = withTests 200 . property $ do
  t <- forAll (genHostile (Range.linear 0 20))
  let e = escapeInline t
  assert (not (T.any isHostile e))
  assert (not (T.any (== '\t') e))

prop_neutraliseOneForOne :: Property
prop_neutraliseOneForOne = withTests 200 . property $ do
  t <- forAll (genHostile (Range.linear 0 20))
  T.length (T.map neutraliseSourceChar t) === T.length t
  -- tabs survive; every other hostile character is replaced
  T.filter (== '\t') (T.map neutraliseSourceChar t) === T.filter (== '\t') t
  assert (not (T.any (\c -> isControl c && c /= '\t') (T.map neutraliseSourceChar t)))
