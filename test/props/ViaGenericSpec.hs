{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}

-- | @deriving Diagnostic via ViaGeneric T@: a diagnostic with no Template
-- Haskell, assembled from the record's structure and a small metadata instance.
module ViaGenericSpec (group) where

import           Control.Exception      (ErrorCall (..), evaluate, try)
import qualified Data.List.NonEmpty     as NE
import           Data.Maybe             (isJust, isNothing)
import           Data.Text              (Text)
import qualified Data.Text              as T
import           GHC.Generics           (Generic)
import           Prettyprinter          (pretty)

import           Hedgehog

import           RenderUtil             (plainConfig, renderG, rightOrErr)
import           Tadka
import           Tadka.Internal.Context (SourceGroup (..), contextSourceGroups)

group :: Group
group = Group "deriving via ViaGeneric"
  [ ("message, code, severity, help and url come from the metadata", prop_metadata)
  , ("labels come from the span fields, named by field",            prop_labels)
  , ("a list of spans gives one label per element",                 prop_listOfSpans)
  , ("a SomeSource field works as the source",                      prop_someSource)
  , ("it renders exactly like genericContext in a hand-written instance", prop_sameAsHandWritten)
  , ("an invalid code is reported with its text, not swallowed",    prop_badCode)
  , ("only the message is required",                                prop_defaults)
  ]

data Unbound = Unbound
  { name   :: Text
  , source :: NamedSource
  , here   :: Span
  , others :: [Span]
  }
  deriving stock (Generic)
  deriving (Diagnostic) via (ViaGeneric Unbound)

instance DiagnosticMeta Unbound where
  diagMessageOf u = "unbound variable " <> pretty (name u)
  diagCodeOf _     = Just "demo::E0001"
  diagSeverityOf _ = SevWarning
  diagHelpOf _     = Just "check the spelling"
  diagUrlOf _      = Just "https://example.org/e/1"

-- | The same record, written by hand with 'genericContext'.
data Manual = Manual { mname :: Text, msource :: NamedSource, mhere :: Span, mothers :: [Span] }
  deriving stock (Generic)

instance Diagnostic Manual where
  message m = "unbound variable " <> pretty (mname m)
  context   = genericContext
  code _     = Just (rightOrErr (mkDiagnosticCode "demo::E0001"))
  severity _ = SevWarning
  help _     = Just "check the spelling"
  url _      = Just (rightOrErr (mkUrl "https://example.org/e/1"))

src0 :: NamedSource
src0 = rightOrErr (mkNamedSource "demo.hs" "let total = price * quantity\n")

span' :: Int -> Int -> Span
span' o n = rightOrErr (mkSpan o n)

sample :: Unbound
sample = Unbound "quantity" src0 (span' 20 8) [span' 4 5, span' 12 3]

labelTexts :: Context -> [Text]
labelTexts ctx = [ T.pack (show t) | SourceGroup _ ls <- contextSourceGroups ctx, Labeled _ _ t <- NE.toList ls ]

prop_metadata :: Property
prop_metadata = withTests 1 . property $ do
  fmap unDiagnosticCode (code sample) === Just "demo::E0001"
  severity sample === SevWarning
  assert (isJust (help sample))
  fmap unUrl (url sample) === Just "https://example.org/e/1"

prop_labels :: Property
prop_labels = withTests 1 . property $ do
  let out = renderG plainConfig sample
  assert ("here" `T.isInfixOf` out)        -- the span field's name is the label text
  assert ("others" `T.isInfixOf` out)

prop_listOfSpans :: Property
prop_listOfSpans = withTests 1 . property $ do
  -- one label for `here`, two for `others`
  length (labelTexts (context sample)) === 3

data FromSome = FromSome { s :: SomeSource, at :: Span }
  deriving stock (Generic)
  deriving (Diagnostic) via (ViaGeneric FromSome)

instance DiagnosticMeta FromSome where
  diagMessageOf _ = "x"

prop_someSource :: Property
prop_someSource = withTests 1 . property $ do
  let d = FromSome (someSource src0) (span' 4 5)
  assert ("price" `T.isInfixOf` renderG plainConfig d)

prop_sameAsHandWritten :: Property
prop_sameAsHandWritten = withTests 1 . property $ do
  let m = Manual "quantity" src0 (span' 20 8) [span' 4 5, span' 12 3]
  -- the two records name their fields differently; the labels are the field names
  let normalise = T.replace "mothers" "others" . T.replace "mhere" "here"
  renderG plainConfig sample === normalise (renderG plainConfig m)

data BadCoded = BadCoded { bs :: NamedSource, bat :: Span }
  deriving stock (Generic)
  deriving (Diagnostic) via (ViaGeneric BadCoded)

instance DiagnosticMeta BadCoded where
  diagMessageOf _ = "x"
  diagCodeOf _    = Just "not a valid code"

prop_badCode :: Property
prop_badCode = withTests 1 . property $ do
  r <- evalIO (try (evaluate (maybe 0 (T.length . unDiagnosticCode) (code (BadCoded src0 (span' 0 1))))))
  case r of
    Left (ErrorCall msg) -> assert ("invalid diagnostic code" `T.isInfixOf` T.pack msg)
    Right _              -> failure

prop_defaults :: Property
prop_defaults = withTests 1 . property $ do
  let d = BadCoded src0 (span' 0 1)
  severity d === SevError
  assert (isNothing (help d))
  assert (isNothing (url d))
