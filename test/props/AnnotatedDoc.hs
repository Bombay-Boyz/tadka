{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The graphical report is a real annotated document: styling lives in the
-- annotations, never in the text, and is applied at one boundary.
module AnnotatedDoc (group) where

import           Data.List.NonEmpty    (NonEmpty (..))
import           Data.Text             (Text)
import qualified Data.Text             as T
import           Prettyprinter         (Doc, LayoutOptions (..), PageWidth (Unbounded), annotate,
                                        layoutPretty)
import           Prettyprinter.Internal (SimpleDocStream (..))

import           Hedgehog       hiding (annotate)

import           RenderUtil            (rightOrErr)
import           Tadka
import           Tadka.Internal.Output (docToTerminal)
import           Tadka.Internal.Terminal (resolvedColor, resolvedHyperlinks, resolvedUnicode)

group :: Group
group = Group "annotated document"
  [ ("the report carries no escape sequence in its text",               prop_noEscapeInText)
  , ("the report carries the annotations that styling is applied from", prop_annotationsPresent)
  , ("one Doc, three outputs: colour, plain, and stripped",             prop_oneDocManyOutputs)
  , ("a nested style returns to the outer style, not to the default",   prop_nestedStyle)
  , ("pureConfig never guesses: Auto is off, Always is kept",           prop_pureConfig)
  , ("renderText agrees with toTerminalText over render",               prop_renderTextAgrees)
  ]

-- | One error with a primary label, a secondary label, and a web URL.
data Rich = Rich NamedSource Url

instance Diagnostic Rich where
  message _ = "unbound variable " <> annotate AnnCode "quantity"
  severity _ = SevError
  url (Rich _ u) = Just u
  context (Rich src _) = mkContextDegrading src
    (  Labeled (rightOrErr (mkSpan 4 5)) Primary   (Just "not in scope")
    :| [Labeled (rightOrErr (mkSpan 12 3)) Secondary (Just "defined here")] )

rich :: Rich
rich = Rich (rightOrErr (mkNamedSource "demo.hs" "let total = price * quantity\n"))
            (rightOrErr (mkUrl "https://example.org/errors/E1"))

-- | The Doc the graphical renderer builds for a configuration.
docFor :: Config -> Doc Ann
docFor cfg = case selectRenderer (pureConfig (withTarget TGraphical cfg)) of
  SomeRenderer r@(Graphical _) -> render r rich
  _                            -> mempty

fullConfig :: Config
fullConfig = withHyperlinkMode HyperlinkAlways
           $ withColorMode ColorAlways
           $ withUnicodeMode UnicodeAlways defaultConfig

annsOf :: Doc Ann -> [Ann]
annsOf = go . layoutPretty (LayoutOptions Unbounded)
  where
    go :: SimpleDocStream Ann -> [Ann]
    go SFail            = []
    go SEmpty           = []
    go (SChar _ s)      = go s
    go (SText _ _ s)    = go s
    go (SLine _ s)      = go s
    go (SAnnPush a s)   = a : go s
    go (SAnnPop s)      = go s

plainOf :: Doc Ann -> Text
plainOf d = case layoutPretty (LayoutOptions Unbounded) d of s -> flat s
  where
    flat :: SimpleDocStream Ann -> Text
    flat SFail          = ""
    flat SEmpty         = ""
    flat (SChar c s)    = T.cons c (flat s)
    flat (SText _ t s)  = t <> flat s
    flat (SLine n s)    = "\n" <> T.replicate n " " <> flat s
    flat (SAnnPush _ s) = flat s
    flat (SAnnPop s)    = flat s

-- | Colour and links are on, and still nothing in the text is an escape: the
-- styling is in the annotations.
prop_noEscapeInText :: Property
prop_noEscapeInText = withTests 1 . property $
  assert (not (T.any (== '\ESC') (plainOf (docFor fullConfig))))

prop_annotationsPresent :: Property
prop_annotationsPresent = withTests 1 . property $ do
  let anns = annsOf (docFor fullConfig)
  assert (AnnSeverity SevError `elem` anns)          -- header word and the primary label
  assert (AnnSecondary 1 `elem` anns)                -- the second label
  assert (AnnCode `elem` anns)                       -- authored markup survives
  assert (any isLink anns)                           -- the URL
  where isLink (AnnLink _) = True
        isLink _           = False

-- | The same Doc renders to a coloured terminal text, to a plain text with
-- backticks, and (annotations dropped) to bare text.
prop_oneDocManyOutputs :: Property
prop_oneDocManyOutputs = withTests 1 . property $ do
  let d      = docFor fullConfig
      colour = docToTerminal True (pure mempty) d
      plain  = docToTerminal False (pure mempty) d
  assert ('\ESC' `T.elem` colour)
  assert ("\ESC]8;;https://example.org/errors/E1" `T.isInfixOf` colour)
  assert ("\ESC]8;;https://example.org/errors/E1" `T.isInfixOf` plain)   -- links are independent of colour
  assert ("`quantity`" `T.isInfixOf` plain)                                -- plain marker for code
  assert (not ("`quantity`" `T.isInfixOf` colour))
  assert ("quantity" `T.isInfixOf` plainOf d)

-- | Emphasis inside a coloured label must end by restoring the label's colour.
prop_nestedStyle :: Property
prop_nestedStyle = withTests 1 . property $ do
  let d   = annotate (AnnSeverity SevError) ("a " <> annotate AnnCode "b" <> " c") :: Doc Ann
      out = docToTerminal True (pure mempty) d
  -- after the inner text: a reset, then the outer style again, then the rest
  assert ("b\ESC[0m\ESC[" `T.isInfixOf` out)
  assert (" c\ESC[0m" `T.isSuffixOf` out)

prop_pureConfig :: Property
prop_pureConfig = withTests 1 . property $ do
  let off = pureConfig defaultConfig
  assert (not (resolvedColor off))
  assert (not (resolvedUnicode off))
  assert (not (resolvedHyperlinks off))
  let on = pureConfig fullConfig
  assert (resolvedColor on)
  assert (resolvedUnicode on)
  assert (resolvedHyperlinks on)

prop_renderTextAgrees :: Property
prop_renderTextAgrees = withTests 1 . property $ do
  let rc = pureConfig (withTarget TGraphical fullConfig)
  case selectRenderer rc of
    SomeRenderer r@(Graphical _) -> renderText r rich === toTerminalText rc (render r rich)
    _                            -> failure
