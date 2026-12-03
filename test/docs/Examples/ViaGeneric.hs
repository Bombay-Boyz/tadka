{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia        #-}
{-# LANGUAGE OverloadedStrings  #-}

-- | Deriving the 'Diagnostic' instance with no Template Haskell: @deriving
-- Diagnostic via ViaGeneric T@.
module Examples.ViaGeneric (example) where

import           Data.Text     (Text)
import           GHC.Generics  (Generic)
import           Prettyprinter (annotate, pretty)

import           Example
import           Tadka

-- 1. The record, and the instance that follows from its shape.

data UnboundVar = UnboundVar
  { name   :: Text
  , source :: NamedSource
  , here   :: Span
  }
  deriving stock (Generic)
  deriving (Diagnostic) via (ViaGeneric UnboundVar)

instance DiagnosticMeta UnboundVar where
  diagMessageOf v = "unbound variable " <> annotate AnnCode (pretty (name v))
  diagCodeOf _    = Just "demo::E0005"
  diagHelpOf _    = Just "check the spelling, or import the name"

-- 2. Using it.

example :: Example
example = Example
  { exName = "via-generic"
  , exRun  = renderPlain sample
  , exMustContain = ["demo::E0005", "`quantity`", "here"]
  }
  where
    sample = UnboundVar
      { name   = "quantity"
      , source = either (error . show) id
                   (mkNamedSource "demo.hs" "let total = price * quantity\n")
      , here   = either (error . show) id (mkSpan 20 8)
      }
