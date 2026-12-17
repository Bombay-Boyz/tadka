{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}

module ViaGenericNoSpans where

import GHC.Generics (Generic)
import Tadka

-- A record with a source but no span has nothing to label:
data NoSpan = NoSpan {s :: NamedSource}
  deriving stock (Generic)
  deriving (Diagnostic) via (ViaGeneric NoSpan)

instance DiagnosticMeta NoSpan where diagMessageOf _ = "x"

-- The instance is used here, so the shape check fires:
use :: NoSpan -> Context
use = context
