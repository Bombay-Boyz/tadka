{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}

module ViaGenericTwoSources where

import GHC.Generics (Generic)
import Tadka

-- Two sources: the labels would not know which one they point into:
data Two = Two {a :: NamedSource, b :: NamedSource, at :: Span}
  deriving stock (Generic)
  deriving (Diagnostic) via (ViaGeneric Two)

instance DiagnosticMeta Two where diagMessageOf _ = "x"

-- The instance is used here, so the shape check fires:
use :: Two -> Context
use = context
