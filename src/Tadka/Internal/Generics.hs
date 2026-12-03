{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- 'OneSourceManySpans' is a compile-time shape guard: its constraints resolve
-- to () or a TypeError and carry no runtime dictionary, so GHC's
-- redundant-constraints check flags them. The guard is intentional.
{-# OPTIONS_GHC -Wno-redundant-constraints #-}

-- | Generic derivation of a diagnostic's 'Context', and the no-Template-Haskell
-- route: @deriving Diagnostic via ViaGeneric T@.
--
-- A record is read field by field. What each field /is/ is decided in exactly
-- one place, the closed type family 'Classify'; the compile-time shape check
-- ('OneSourceManySpans') and the run-time collection ('GCollect') are both
-- driven from it, so they cannot disagree about a field, and no run-time type
-- test ('Data.Typeable.cast') is involved.
--
-- No compatibility guarantee.
module Tadka.Internal.Generics
  ( genericContext
  , GCollect
  , ViaGeneric (..)
  , DiagnosticMeta (..)
  ) where

import           Data.Kind                 (Constraint, Type)
import           Data.Proxy                (Proxy (..))
import           Data.Text                 (Text)
import qualified Data.Text                 as T
import           GHC.Generics
import           GHC.TypeLits              (ErrorMessage (..), Nat, TypeError, type (+))
import           Prettyprinter             (Doc, pretty)

import           Tadka.Internal.Ann        (Ann)
import           Tadka.Internal.Context    (Context (..), buildContext)
import           Tadka.Internal.Diagnostic (Diagnostic (..))
import           Tadka.Internal.SourceCode (SomeSource, someSource)
import           Tadka.Internal.Span       (Span)
import           Tadka.Internal.Types      (DiagnosticCode, NamedSource, Severity (..), Url,
                                            mkDiagnosticCode, mkUrl)

-- ---------------------------------------------------------------------------
-- One classification of fields
-- ---------------------------------------------------------------------------

-- | What a record field contributes to a diagnostic.
data FieldKind
  = KSource   -- ^ a 'NamedSource' or a 'SomeSource': the text the labels point into
  | KSpan     -- ^ one 'Span': one label
  | KSpans    -- ^ a list of 'Span': one label per element
  | KOther    -- ^ anything else: ignored

-- | The single place that says which kind a field type is.
type family Classify (c :: Type) :: FieldKind where
  Classify NamedSource = 'KSource
  Classify SomeSource  = 'KSource
  Classify Span        = 'KSpan
  Classify [Span]      = 'KSpans
  Classify c           = 'KOther

-- ---------------------------------------------------------------------------
-- Run-time collection
-- ---------------------------------------------------------------------------

-- | What a record contributes: its sources, and its labelled spans, labelled
-- by field name.
type Collected = ([SomeSource], [(Text, Span)])

-- | Collect one field according to its 'FieldKind'.
class GField (k :: FieldKind) c where
  gfield :: Proxy k -> String -> c -> Collected

-- | A source-typed field: 'NamedSource' or 'SomeSource'.
class ToSource c where
  toSource :: c -> SomeSource

instance ToSource NamedSource where toSource = someSource
instance ToSource SomeSource  where toSource = id

instance ToSource c => GField 'KSource c where
  gfield _ _ v = ([toSource v], [])

instance c ~ Span => GField 'KSpan c where
  gfield _ name v = ([], [(T.pack name, v)])

instance c ~ [Span] => GField 'KSpans c where
  gfield _ name vs = ([], [ (T.pack name, v) | v <- vs ])

instance GField 'KOther c where
  gfield _ _ _ = ([], [])

class GCollect f where
  gcollect :: f p -> Collected

instance GCollect f => GCollect (M1 D d f) where gcollect (M1 x) = gcollect x
instance GCollect f => GCollect (M1 C c f) where gcollect (M1 x) = gcollect x

instance (GCollect a, GCollect b) => GCollect (a :*: b) where
  gcollect (a :*: b) = gcollect a <> gcollect b

instance (Selector s, GField (Classify c) c) => GCollect (M1 S s (K1 R c)) where
  gcollect m@(M1 (K1 v)) = gfield (Proxy :: Proxy (Classify c)) (selName m) v

instance GCollect U1 where gcollect _ = ([], [])
instance GCollect V1 where gcollect _ = ([], [])

-- ---------------------------------------------------------------------------
-- Compile-time shape check, from the same classification
-- ---------------------------------------------------------------------------

-- | A record is accepted when it has exactly one source field and at least one
-- span field (single or list); otherwise a readable compile error says which.
type OneSourceManySpans e =
  ( CheckSource (Count 'KSource (Rep e))
  , CheckSpans  (Count 'KSpan (Rep e) + Count 'KSpans (Rep e))
  )

-- | How many fields of a kind a generic representation has.
type family Count (k :: FieldKind) (f :: Type -> Type) :: Nat where
  Count k (M1 D d f)  = Count k f
  Count k (M1 C c f)  = Count k f
  Count k (a :*: b)   = Count k a + Count k b
  Count k (M1 S s (K1 R c)) = CountIf (SameKind k (Classify c))
  Count k U1          = 0
  Count k V1          = 0

-- | @1@ when the two kinds are equal, @0@ otherwise.
type family SameKind (a :: FieldKind) (b :: FieldKind) :: Bool where
  SameKind a a = 'True
  SameKind a b = 'False

type family CountIf (b :: Bool) :: Nat where
  CountIf 'True  = 1
  CountIf 'False = 0

type family CheckSource (n :: Nat) :: Constraint where
  CheckSource 1 = ()
  CheckSource n = TypeError
    ('Text "genericContext: the record must have exactly one NamedSource field (or one SomeSource field), but has "
       ':<>: 'ShowType n)

type family CheckSpans (n :: Nat) :: Constraint where
  CheckSpans 0 = TypeError
    ('Text "genericContext: the record must have at least one Span field")
  CheckSpans n = ()

-- ---------------------------------------------------------------------------
-- genericContext
-- ---------------------------------------------------------------------------

-- | Derive 'context' for a record with one 'NamedSource' (or 'SomeSource')
-- field and one or more 'Span' (or @['Span']@) fields. Each span is labelled
-- with its field's name. Intended as @context = genericContext@ inside an
-- otherwise hand-written 'Tadka.Diagnostic' instance; for a diagnostic with no
-- other code at all, see 'ViaGeneric'.
genericContext
  :: forall e
   . (Generic e, GCollect (Rep e), OneSourceManySpans e)
  => e -> Context
genericContext e =
  case gcollect (from e) of
    (src : _, labels) -> buildContext src [ (sp, Just (pretty nm)) | (nm, sp) <- labels ]
    ([], _)           -> NoContext   -- unreachable given 'OneSourceManySpans'

-- ---------------------------------------------------------------------------
-- The no-Template-Haskell route
-- ---------------------------------------------------------------------------

-- | The small, declarative, per-type facts a diagnostic needs beyond its
-- fields. Only the message is required.
--
-- @
-- data UnboundVar = UnboundVar { name :: Text, src :: NamedSource, here :: Span }
--   deriving stock Generic
--   deriving Diagnostic via ViaGeneric UnboundVar
--
-- instance DiagnosticMeta UnboundVar where
--   diagMessageOf v = \"unbound variable \" <> annotate AnnCode (pretty (name v))
--   diagCodeOf _    = Just \"demo::E0001\"
-- @
class DiagnosticMeta e where
  -- | The message.
  diagMessageOf :: e -> Doc Ann

  -- | The code, as text. An invalid code is a programming error and stops
  -- with a message naming it the first time the code is read.
  diagCodeOf :: Proxy e -> Maybe Text
  diagCodeOf _ = Nothing

  -- | The severity (default: error).
  diagSeverityOf :: Proxy e -> Severity
  diagSeverityOf _ = SevError

  -- | The help text.
  diagHelpOf :: Proxy e -> Maybe (Doc Ann)
  diagHelpOf _ = Nothing

  -- | The documentation URL, as text; checked like the code.
  diagUrlOf :: Proxy e -> Maybe Text
  diagUrlOf _ = Nothing

  {-# MINIMAL diagMessageOf #-}

-- | A wrapper for @deriving Diagnostic via ViaGeneric T@: the 'Tadka.Diagnostic'
-- instance of a record is assembled from its 'Generic' structure (the labels)
-- and its 'DiagnosticMeta' (the rest), with no Template Haskell. The shape is
-- checked at compile time, with the same errors 'genericContext' gives.
newtype ViaGeneric e = ViaGeneric e

instance (Generic e, GCollect (Rep e), OneSourceManySpans e, DiagnosticMeta e)
      => Diagnostic (ViaGeneric e) where
  message  (ViaGeneric e) = diagMessageOf e
  context  (ViaGeneric e) = genericContext e
  severity _              = diagSeverityOf (Proxy :: Proxy e)
  help     _              = diagHelpOf (Proxy :: Proxy e)
  code     _              = checkedCode <$> diagCodeOf (Proxy :: Proxy e)
  url      _              = checkedUrl  <$> diagUrlOf  (Proxy :: Proxy e)

checkedCode :: Text -> DiagnosticCode
checkedCode t = either (\err -> error ("DiagnosticMeta: invalid diagnostic code " <> show t <> ": " <> show err)) id
                  (mkDiagnosticCode t)

checkedUrl :: Text -> Url
checkedUrl t = either (\err -> error ("DiagnosticMeta: invalid URL " <> show t <> ": " <> show err)) id (mkUrl t)
