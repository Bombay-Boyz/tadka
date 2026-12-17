-- No compatibility guarantee.
module Tadka.Internal.Ann
  ( Ann (..),
  )
where

import Tadka.Internal.Types (Severity, Url)

-- | A semantic annotation on a piece of a report.
--
-- The graphical renderer produces a @'Prettyprinter.Doc' 'Ann'@ in which every
-- piece that deserves styling carries one of these, and no colour or link has
-- been baked into the text. The styling is applied afterwards, at one boundary
-- ('Tadka.renderText', or 'Tadka.toTerminalText' for a 'Doc' you hold), so the
-- same report can be shown on a terminal, written without colour, or turned into
-- HTML or a UI widget by interpreting the annotations yourself.
data Ann
  = -- | emphasised text in a message
    AnnEmphasis
  | -- | code or an identifier in a message
    AnnCode
  | -- | a file name in a message
    AnnFilename
  | -- | a keyword in a message
    AnnKeyword
  | -- | the severity word of the header, and the marker of a primary label,
    -- in the severity's colour
    AnnSeverity Severity
  | -- | the marker and text of a secondary label; the number is the label's
    -- position, which selects its colour from the palette
    AnnSecondary Int
  | -- | text that links to a (web) URL
    AnnLink Url
  | -- | a source line coloured by a 'Tadka.Highlighter'. Its text carries the
    -- highlighter's own SGR escape sequences, which are the one place raw
    -- escapes appear in a report; a consumer that does not render to a terminal
    -- should strip them (see 'Tadka.stripSgr').
    AnnHighlighted
  deriving (Eq, Show)
