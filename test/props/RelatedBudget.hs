{-# LANGUAGE OverloadedStrings #-}

-- | The @related@ walk is bounded by a node budget as well as by depth, so a
-- cheap, cyclic structure with no 'diagnosticId' cannot exhaust memory in the
-- error path.
module RelatedBudget (group) where

import           Data.Text                (Text)
import qualified Data.Text                as T
import           Numeric.Natural          (Natural)
import           Prettyprinter            (pretty)

import           Hedgehog
import qualified Hedgehog.Gen             as Gen
import qualified Hedgehog.Range           as Range

import           RenderUtil               (plainConfig, renderG, renderJ, renderN)
import           Tadka
import           Tadka.Internal.Related
                   (RelatedTree (..), TerminationReason (..), flattenRelated,
                    walkRelatedLimited)

group :: Group
group = Group "related node budget"
  [ ("a walk never visits more nodes than its budget",             prop_nodeCount)
  , ("a walk over a structurally infinite list terminates",         prop_infinite)
  , ("an ample budget leaves the walk untouched",                   prop_ample)
  , ("every renderer stays small on a hostile cyclic structure",    prop_renderersBounded)
  , ("a budget stop is reported in each renderer",                  prop_reported)
  ]

-- | @b@ related copies of itself, with no identity: nothing but the depth and
-- node budgets can cut it short.
newtype Fan = Fan Int

instance Diagnostic Fan where
  message _       = pretty ("fan" :: Text)
  related (Fan b) = replicate b (SomeDiagnostic (Fan b))

-- | An infinite @related@ list.
data Endless = Endless

instance Diagnostic Endless where
  message _ = pretty ("endless" :: Text)
  related _ = repeat (SomeDiagnostic Endless)

nodeCount :: RelatedTree -> Int
nodeCount = length . flattenRelated

prop_nodeCount :: Property
prop_nodeCount = withTests 200 . property $ do
  b     <- forAll (Gen.int (Range.linear 0 6))
  depth <- forAll (Gen.integral (Range.linear 0 10)) :: PropertyT IO Natural
  limit <- forAll (Gen.integral (Range.linear 0 300)) :: PropertyT IO Natural
  let t = walkRelatedLimited depth limit (SomeDiagnostic (Fan b))
  assert (nodeCount t <= fromIntegral (max 1 limit))

prop_infinite :: Property
prop_infinite = withTests 1 . property $ do
  let t = walkRelatedLimited 8 50 (SomeDiagnostic Endless)
  nodeCount t === 50
  assert (relatedTermination t == BudgetTruncated)

prop_ample :: Property
prop_ample = withTests 1 . property $ do
  -- 1 + 2 + 4 = 7 nodes at depth 2: well inside the budget.
  let t = walkRelatedLimited 2 500 (SomeDiagnostic (Fan 2))
  nodeCount t === 7
  assert (all ((/= BudgetTruncated) . snd) (flattenRelated t))

prop_renderersBounded :: Property
prop_renderersBounded = withTests 1 . property $ do
  -- Branching 6 at the default depth of 8 is about two million nodes unbounded.
  let d   = Fan 6
      cfg = withRelatedNodeLimit 200 plainConfig
  assert (T.length (renderG cfg d) < 100000)
  assert (T.length (renderN cfg d) < 100000)
  assert (T.length (renderJ cfg d) < 400000)

prop_reported :: Property
prop_reported = withTests 1 . property $ do
  let d   = Fan 3
      cfg = withRelatedNodeLimit 20 plainConfig
  assert ("further related diagnostics omitted" `T.isInfixOf` renderG cfg d)
  assert ("Further related diagnostics were omitted" `T.isInfixOf` renderN cfg d)
  assert ("\"truncated\":true" `T.isInfixOf` renderJ cfg d)
