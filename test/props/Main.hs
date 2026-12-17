-- | Property test suite entry point. Each phase contributes a Hedgehog 'Group';
-- Main runs them all and fails if any property fails.
module Main (main) where

import AnnotatedDoc qualified
import Bridge qualified
import Cause qualified
import CauseFull qualified
import ConfigDispatch qualified
import ContextLines qualified
import Control.Monad (unless)
import DeriveSpec qualified
import DeriveSum qualified
import EdgeCases qualified
import Fuzz qualified
import GHC.IO.Encoding (setLocaleEncoding, utf8)
import GenericsSpec qualified
import GraphicalSpec qualified
import Hedgehog (checkParallel)
import HighlightRender qualified
import HighlightSafety qualified
import HostileText qualified
import Hyperlink qualified
import InstanceLaws qualified
import JsonSpec qualified
import LabelCollection qualified
import Labels qualified
import LayoutSpec qualified
import LinePlanSpec qualified
import MultiLine qualified
import MultiSource qualified
import NarratableSpec qualified
import PanicHook qualified
import PrimitiveTypes qualified
import PublicApi qualified
import RelatedBudget qualified
import RelatedWalk qualified
import RenderTotality qualified
import SafeDefaults qualified
import Source qualified
import SourceLaws qualified
import SourceRender qualified
import SpanResolution qualified
import System.Exit (exitFailure)
import Tabs qualified
import TermColor qualified
import Unicode qualified
import ViaGenericSpec qualified

main :: IO ()
main = do
  setLocaleEncoding utf8 -- tadka emits Unicode; be locale-independent
  results <- traverse checkParallel [PrimitiveTypes.group, SpanResolution.group, RelatedWalk.group, ConfigDispatch.group, GraphicalSpec.group, NarratableSpec.group, JsonSpec.group, DeriveSpec.group, GenericsSpec.group, RenderTotality.group, MultiSource.group, DeriveSum.group, Tabs.group, TermColor.group, Hyperlink.group, LabelCollection.group, Labels.group, Cause.group, Source.group, LinePlanSpec.group, LayoutSpec.group, MultiLine.group, EdgeCases.group, Unicode.group, HighlightSafety.group, SourceLaws.group, HighlightRender.group, SourceRender.group, CauseFull.group, Bridge.group, ContextLines.group, PublicApi.group, PanicHook.group, HostileText.group, ViaGenericSpec.group, AnnotatedDoc.group, SafeDefaults.group, Fuzz.group, InstanceLaws.group, RelatedBudget.group]
  unless (and results) exitFailure
