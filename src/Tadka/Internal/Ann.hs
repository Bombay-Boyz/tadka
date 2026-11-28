
-- No compatibility guarantee.
module Tadka.Internal.Ann
  ( Ann (..)
  ) where


-- | A semantic annotation on a piece of a message, label or help text: emphasis,
-- code, a file name, or a keyword. A renderer turns each into styling (ANSI
-- attributes on a terminal, plain markers without colour) at its own boundary.
data Ann
  = AnnEmphasis
  | AnnCode
  | AnnFilename
  | AnnKeyword
  deriving (Eq, Show, Enum, Bounded)
