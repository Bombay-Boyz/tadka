{-# LANGUAGE OverloadedStrings #-}

-- | The one place where annotations become bytes.
--
-- A report is a @'Doc' 'Ann'@: layout, text and semantic annotations, with no
-- colour and no escape sequence in it (apart from highlighted source lines, see
-- 'AnnHighlighted'). 'toTerminalText' interprets the annotations: ANSI styling
-- and OSC 8 links on a terminal, plain markers and no styling otherwise.
--
-- Nested annotations are handled with a style stack, so text emphasised inside
-- a coloured label comes back to the label's colour afterwards instead of to
-- the terminal default.
--
-- No compatibility guarantee.
module Tadka.Internal.Output
  ( toTerminalText
  , docToTerminal
  , toPlainText
  , severityStyle
  , labelStyle
  ) where

import           Data.List.NonEmpty            (NonEmpty (..))
import qualified Data.List.NonEmpty            as NE
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import           Prettyprinter                 (Doc, LayoutOptions (..), PageWidth (Unbounded),
                                                annotate, layoutPretty, pretty)
import           Prettyprinter.Render.Terminal (AnsiStyle, Color (..), bold, color, italicized,
                                                underlined)
import qualified Prettyprinter.Render.Terminal as Term
import qualified Prettyprinter.Render.Text     as Plain
import           Prettyprinter.Render.Util.SimpleDocTree (SimpleDocTree (..), treeForm)

import           Tadka.Internal.Ann            (Ann (..))
import           Tadka.Internal.Config         (configPalette)
import           Tadka.Internal.Highlight      (stripSgr)
import           Tadka.Internal.Terminal       (ResolvedConfig, resolvedColor, resolvedConfig)
import           Tadka.Internal.Types          (Severity (..), unUrl)

-- | A report as text, with the styling the 'ResolvedConfig' asks for: colour
-- and highlighted source when colour is on, plain markers (backticks around
-- code, quotes around file names) when it is off. Links are written wherever the
-- renderer put one; the renderer only does so when the configuration enables
-- them.
toTerminalText :: ResolvedConfig -> Doc Ann -> Text
toTerminalText rc = docToTerminal (resolvedColor rc) (configPalette (resolvedConfig rc))

-- | 'toTerminalText' from its two ingredients: whether to colour, and the
-- palette that secondary labels cycle through.
docToTerminal :: Bool -> NonEmpty AnsiStyle -> Doc Ann -> Text
docToTerminal col palette = renderTree col palette [] . treeForm . layoutPretty (LayoutOptions Unbounded)

-- | A report as text with every annotation dropped: no colour, no markers, no
-- links. For comparisons and for logs that must never contain an escape.
toPlainText :: Doc Ann -> Text
toPlainText = Plain.renderStrict . layoutPretty (LayoutOptions Unbounded)

renderTree :: Bool -> NonEmpty AnsiStyle -> [AnsiStyle] -> SimpleDocTree Ann -> Text
renderTree col palette = go
  where
    go _     STEmpty      = ""
    go _     (STChar c)   = T.singleton c
    go _     (STText _ t) = t
    go _     (STLine n)   = "\n" <> T.replicate n " "
    go stack (STConcat ts) = T.concat (map (go stack) ts)
    go stack (STAnn ann inner) = case ann of
      AnnLink u ->
        "\ESC]8;;" <> unUrl u <> "\ESC\\" <> go stack inner <> "\ESC]8;;\ESC\\"
      AnnHighlighted
        | col       -> go stack inner
        | otherwise -> stripSgr (go stack inner)
      _ | col         -> styled stack (styleOf ann) inner
        | otherwise   -> marker ann <> go stack inner <> marker ann

    -- Open the style on top of the active ones, render the inside, then go back
    -- to exactly the styles that were active before.
    styled stack s inner =
      let stack' = stack ++ [s]
      in sgr stack' <> go stack' inner <> reset <> sgr stack

    styleOf :: Ann -> AnsiStyle
    styleOf AnnEmphasis      = bold <> italicized
    styleOf AnnCode          = italicized
    styleOf AnnFilename      = underlined
    styleOf AnnKeyword       = bold
    styleOf (AnnSeverity s)  = severityStyle s
    styleOf (AnnSecondary i) = labelStyle palette i
    styleOf (AnnLink _)      = mempty
    styleOf AnnHighlighted   = mempty

-- | The plain-text marker around an annotation when colour is off, so the
-- information is not lost on a plain terminal.
marker :: Ann -> Text
marker AnnCode     = "`"
marker AnnFilename = "\""
marker _           = ""

-- | The escape sequence that switches on the combination of the given styles
-- (the empty string for no styles).
sgr :: [AnsiStyle] -> Text
sgr []     = ""
sgr styles = T.takeWhile (/= '\1') $
  Term.renderStrict (layoutPretty (LayoutOptions Unbounded)
                       (annotate (mconcat styles) (pretty ("\1" :: Text))))

-- | Back to the terminal's default style.
reset :: Text
reset = "\ESC[0m"

-- | Header colour by severity (bold, in a conventional hue).
severityStyle :: Severity -> AnsiStyle
severityStyle SevError   = color Red    <> bold
severityStyle SevWarning = color Yellow <> bold
severityStyle SevAdvice  = color Blue   <> bold

-- | The palette entry for secondary label @i@: entry @i `mod` p@ for a palette
-- of length @p@.
labelStyle :: NonEmpty AnsiStyle -> Int -> AnsiStyle
labelStyle xs i = case drop (i `mod` NE.length xs) (NE.toList xs) of
  (x : _) -> x
  []      -> NE.head xs  -- unreachable: 0 <= i `mod` n < n
