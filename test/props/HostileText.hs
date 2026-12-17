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
import           Tadka.Internal.Sanitize    (escapeInline, isHostile, neutraliseSourceChar, neutraliseSourceText)

group :: Group
group = Group "hostile text"
  [ ("no escape or bidi character survives in a source name (graphical, narratable)", prop_nameSafe)
  , ("none survives in a message, a source name or a source line",                      prop_noHostileCharsInOutput)
  , ("a source line keeps its width: carets do not move",                               prop_caretsStayPut)
  , ("a source name is escaped visibly, not dropped",                                   prop_nameVisible)
  , ("escapeInline output contains no hostile character",                               prop_escapeInlineClean)
  , ("neutraliseSourceChar is one-for-one and keeps tabs",                              prop_neutraliseOneForOne)
  , ("invisible characters that ordinary text needs are kept",                          prop_legitimateInvisiblesKept)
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
  , '\x200B', '\x2060', '\x2061', '\x2062', '\x2063', '\x2064'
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
mkDemo name txt = mkDemoMsg "problem" name txt

mkDemoMsg :: Text -> Text -> Text -> Demo
mkDemoMsg msg name txt = Demo msg (rightOrErr (mkNamedSource name txt))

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

-- | The same property for every field at once: a hostile message, a hostile
-- source name and hostile source text, on both terminal-facing targets.
prop_noHostileCharsInOutput :: Property
prop_noHostileCharsInOutput = withTests 300 . property $ do
  m <- forAll (genHostile (Range.linear 0 12))
  n <- forAll (T.cons 'f' <$> genHostile (Range.linear 0 8))
  t <- forAll (genHostile (Range.linear 0 24))
  let d = mkDemoMsg m n t
  assert (not (leaks (renderG plainConfig d)))
  assert (not (leaks (renderN plainConfig d)))

-- | Neutralising is one for one, so a label under hostile text sits in the same
-- column as it would under ordinary text of the same length.
prop_caretsStayPut :: Property
prop_caretsStayPut = withTests 100 . property $ do
  -- Width-1 characters only: a tab expands by tab stop and CJK is double width,
  -- neither of which is what is under test.
  pre <- forAll (Gen.text (Range.linear 0 10)
                   (Gen.frequency [ (4, Gen.element (filter (/= '\t') hostileChars))
                                  , (3, Gen.alphaNum) ]))
  let ordinary = T.replicate (T.length pre) "x"
      src t    = rightOrErr (mkNamedSource "f.hs" (t <> "TARGET\n"))
      span'    = rightOrErr (mkSpan (T.length pre) 6)
      diag t   = SnippetDemo (src t) span'
      caretCol out = T.length (T.takeWhile (/= '^') (lastCaretLine out))
  caretCol (renderG plainConfig (diag pre)) === caretCol (renderG plainConfig (diag ordinary))
  where
    lastCaretLine out = case filter (T.any (== '^')) (T.lines out) of
      (l : _) -> l
      []      -> ""

data SnippetDemo = SnippetDemo NamedSource Span

instance Diagnostic SnippetDemo where
  message _ = pretty ("problem" :: Text)
  context (SnippetDemo src sp) =
    mkContextDegrading src (Labeled sp Primary Nothing :| [])

-- | Emoji joiners, flag tag sequences, a byte-order mark, a soft hyphen and an
-- Arabic number sign are ordinary text; neutralising them would corrupt it.
prop_legitimateInvisiblesKept :: Property
prop_legitimateInvisiblesKept = withTests 1 . property $ do
  let family  = "\x1F468\x200D\x1F469\x200D\x1F467"
      england = "\x1F3F4\xE0067\xE0062\xE0065\xE006E\xE0067\xE007F"
      others  = "\xFEFF" <> "co\xAD" <> "op" <> "\x0600" <> "1" <> "\x200C"
      txt     = family <> england <> others :: Text
  neutraliseSourceText txt === txt
