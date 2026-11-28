{-# LANGUAGE ExistentialQuantification #-}

-- | The 'Diagnostic' class: how to present an error, and 'SomeDiagnostic', a
-- diagnostic of any type. Only 'message' is required; every other method has
-- a default.
--
-- No compatibility guarantee for this module's path; the names are
-- re-exported from "Tadka".
module Tadka.Internal.Diagnostic
  ( Diagnostic (..)
  , SomeDiagnostic (..)
  ) where

import           Prettyprinter        (Doc)

import           Tadka.Internal.Ann     (Ann)
import           Tadka.Internal.Context (Context (NoContext))
import           Tadka.Internal.Types
                   (DiagnosticCode, DiagnosticId, Severity (SevError), Url)

-- | Everything a renderer needs from an error value. Only 'message' is
-- required; every other method has a total default.
class Diagnostic e where
  -- | The headline message. Mandatory.
  message      :: e -> Doc Ann
  -- | Source-anchored labels, already resolved-or-explicitly-stale.
  context      :: e -> Context
  -- | An optional documented error code (e.g. @tadka::E0001@).
  code         :: e -> Maybe DiagnosticCode
  -- | Severity; defaults to 'SevError'.
  severity     :: e -> Severity
  -- | Optional help text.
  help         :: e -> Maybe (Doc Ann)
  -- | Optional documentation URL.
  url          :: e -> Maybe Url
  -- | Related diagnostics, walked as a (possibly cyclic) chain.
  related      :: e -> [SomeDiagnostic]
  -- | Opt-in identity, used solely for cycle detection in @related@ walks.
  diagnosticId :: e -> Maybe DiagnosticId
  -- | The underlying cause, rendered as a linear \"caused by\" chain, separate
  -- from the (tree-shaped) @related@ diagnostics. Defaults to 'Nothing'.
  diagnosticCause :: e -> Maybe SomeDiagnostic

  context      _ = NoContext
  code         _ = Nothing
  severity     _ = SevError
  help         _ = Nothing
  url          _ = Nothing
  related      _ = []
  diagnosticId _ = Nothing
  diagnosticCause _ = Nothing

  {-# MINIMAL message #-}

-- | An existentially-wrapped diagnostic. No @Show@ constraint: every operation
-- a renderer performs goes through 'Diagnostic''s methods.
data SomeDiagnostic = forall e. Diagnostic e => SomeDiagnostic e

-- | A 'SomeDiagnostic' is itself a diagnostic that answers every question as
-- the value it wraps does, so the value 'Tadka.Internal.Exception.catchDiagnostic'
-- hands back can be reported directly: @reportDiagnostic cfg someDiagnostic@.
-- Rendering @SomeDiagnostic e@ is identical to rendering @e@.
instance Diagnostic SomeDiagnostic where
  message         (SomeDiagnostic e) = message e
  context         (SomeDiagnostic e) = context e
  code            (SomeDiagnostic e) = code e
  severity        (SomeDiagnostic e) = severity e
  help            (SomeDiagnostic e) = help e
  url             (SomeDiagnostic e) = url e
  related         (SomeDiagnostic e) = related e
  diagnosticId    (SomeDiagnostic e) = diagnosticId e
  diagnosticCause (SomeDiagnostic e) = diagnosticCause e
