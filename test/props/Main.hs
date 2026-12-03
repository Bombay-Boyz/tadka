-- | Property test suite entry point. Each phase contributes a Hedgehog 'Group';
-- Main runs them all and fails if any property fails.
module Main (main) where

import           Control.Monad   (unless)
import           GHC.IO.Encoding (setLocaleEncoding, utf8)
import           System.Exit     (exitFailure)

import           Hedgehog        (checkParallel)

import qualified PrimitiveTypes
import qualified SpanResolution
import qualified RelatedWalk
import qualified ConfigDispatch
import qualified GraphicalSpec
import qualified NarratableSpec
import qualified JsonSpec
import qualified DeriveSpec
import qualified GenericsSpec
import qualified RenderTotality
import qualified MultiSource
import qualified DeriveSum
import qualified Tabs
import qualified TermColor
import qualified Hyperlink
import qualified LabelCollection
import qualified Labels
import qualified Cause
import qualified Source
import qualified LinePlanSpec
import qualified LayoutSpec
import qualified MultiLine
import qualified EdgeCases
import qualified Unicode
import qualified HighlightSafety
import qualified SourceLaws
import qualified HighlightRender
import qualified SourceRender
import qualified CauseFull
import qualified Bridge
import qualified ContextLines
import qualified PublicApi
import qualified PanicHook
import qualified HostileText
import qualified ViaGenericSpec
import qualified AnnotatedDoc
import qualified SafeDefaults
import qualified Fuzz
import qualified InstanceLaws
import qualified RelatedBudget

main :: IO ()
main = do
  setLocaleEncoding utf8   -- tadka emits Unicode; be locale-independent
  results <- traverse checkParallel [PrimitiveTypes.group, SpanResolution.group, RelatedWalk.group, ConfigDispatch.group, GraphicalSpec.group, NarratableSpec.group, JsonSpec.group, DeriveSpec.group, GenericsSpec.group, RenderTotality.group, MultiSource.group, DeriveSum.group, Tabs.group, TermColor.group, Hyperlink.group, LabelCollection.group, Labels.group, Cause.group, Source.group, LinePlanSpec.group, LayoutSpec.group, MultiLine.group, EdgeCases.group, Unicode.group, HighlightSafety.group, SourceLaws.group, HighlightRender.group, SourceRender.group, CauseFull.group, Bridge.group, ContextLines.group, PublicApi.group, PanicHook.group, HostileText.group, ViaGenericSpec.group, AnnotatedDoc.group, SafeDefaults.group, Fuzz.group, InstanceLaws.group, RelatedBudget.group]
  unless (and results) exitFailure
