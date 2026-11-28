
--
-- No compatibility guarantee.
module Tadka.Internal.Related
  ( TerminationReason (..)
  , RelatedTree (..)
  , defaultRelatedDepth
  , defaultRelatedNodeLimit
  , walkRelated
  , walkRelatedLimited
  , walkCauses
  , flattenRelated
  ) where

import           Data.Set                (Set)
import qualified Data.Set                as Set
import           Numeric.Natural         (Natural)

import           Tadka.Internal.Diagnostic
                   (Diagnostic (diagnosticCause, diagnosticId, related), SomeDiagnostic (..))
import           Tadka.Internal.Types    (DiagnosticId)

-- | Why a node's @related@ list is represented the way it is.
data TerminationReason
  = NotTerminated
    -- ^ fully expanded (its children — themselves possibly truncated — are present).
  | DepthTruncated
    -- ^ the node has related diagnostics, but the depth budget was exhausted;
    -- children omitted. A handler renders "(N more related diagnostics
    -- omitted)", computing N as @length (related d)@.
  | CycleOmitted
    -- ^ this node's 'diagnosticId' was already on the current path; it is not
    -- descended into again. A handler renders "(cycle omitted)".
  | BudgetTruncated
    -- ^ the walk's total node budget ran out while this node's children were
    -- being expanded: the children that were reached are present, the rest are
    -- not. No count is given, because a @related@ list may be infinite. A
    -- handler renders "(further related diagnostics omitted)".
  deriving (Eq, Show, Enum, Bounded)

-- | The result of a walk: a diagnostic, its expanded children (empty when
-- truncated), and why. This is the renderer-agnostic shape all handlers consume.
data RelatedTree = RelatedTree
  { relatedDiag        :: SomeDiagnostic
  , relatedChildren    :: [RelatedTree]
  , relatedTermination :: TerminationReason
  }


-- | The default depth limit for walking @related@ diagnostics.
defaultRelatedDepth :: Natural
defaultRelatedDepth = 8

-- | The default cap on the total number of diagnostics one walk may visit.
--
-- Depth alone does not bound a walk: a structure that lists @b@ related
-- diagnostics at every level, and sets no 'diagnosticId' that would let cycle
-- detection cut it short, has on the order of @b ^ depth@ nodes. The node
-- limit bounds the work, and so the size of the report, whatever the shape.
defaultRelatedNodeLimit :: Natural
defaultRelatedNodeLimit = 500

-- | 'walkRelatedLimited' with 'defaultRelatedNodeLimit'.
walkRelated :: Natural -> SomeDiagnostic -> RelatedTree
walkRelated depth = walkRelatedLimited depth defaultRelatedNodeLimit

-- | Walk a diagnostic and its @related@ chain into a 'RelatedTree', detecting
-- cycles by 'diagnosticId', bounding depth by the first budget and the total
-- number of visited diagnostics by the second. Total for any input, even a
-- structurally infinite one, because both budgets are finite.
--
-- Every visited diagnostic, including the root, a cycle marker and a depth
-- marker, costs one unit of the node budget. A node limit of 0 is treated as
-- 1, so the root is always present.
walkRelatedLimited :: Natural -> Natural -> SomeDiagnostic -> RelatedTree
walkRelatedLimited depthLimit nodeLimit root =
  fst (go depthLimit Set.empty (max 1 nodeLimit) root)
  where
    -- @budget@ is at least 1 on entry. The result carries what is left.
    go :: Natural -> Set DiagnosticId -> Natural -> SomeDiagnostic -> (RelatedTree, Natural)
    go depth visited budget sd@(SomeDiagnostic e) =
      case diagnosticId e of
        Just i | i `Set.member` visited ->
          (RelatedTree sd [] CycleOmitted, budget - 1)
        mId ->
          let visited' = maybe visited (`Set.insert` visited) mId
              kids     = related e
          in if null kids
               then (RelatedTree sd [] NotTerminated, budget - 1)
               else if depth == 0
                      then (RelatedTree sd [] DepthTruncated, budget - 1)
                      else expand depth visited' (budget - 1) sd kids

    -- Expand the children in order until they run out or the budget does.
    expand :: Natural -> Set DiagnosticId -> Natural -> SomeDiagnostic -> [SomeDiagnostic]
           -> (RelatedTree, Natural)
    expand depth visited budget sd = loop budget []
      where
        loop b acc []         = (RelatedTree sd (reverse acc) NotTerminated, b)
        loop 0 acc (_ : _)    = (RelatedTree sd (reverse acc) BudgetTruncated, 0)
        loop b acc (k : ks)   =
          let (t, b') = go (depth - 1) visited b k
          in loop b' (t : acc) ks

-- | Pre-order flatten to @(diagnostic, reason)@ pairs. Convenient for handlers
-- that render a flat list and for tests.
flattenRelated :: RelatedTree -> [(SomeDiagnostic, TerminationReason)]
flattenRelated (RelatedTree d kids term) =
  (d, term) : concatMap flattenRelated kids


-- | Follow 'diagnosticCause' from a root into a linear chain, up to a depth
-- budget and with cycle detection by 'diagnosticId' (a cause whose id was
-- already seen ends the chain). Returns the causes in order, excluding the
-- root. Total: the budget bounds depth and the visited set bounds cycles.
walkCauses :: Natural -> SomeDiagnostic -> [SomeDiagnostic]
walkCauses limit root@(SomeDiagnostic e0) = go limit (seed e0) root
  where
    seed e = maybe Set.empty (`Set.insert` Set.empty) (diagnosticId e)
    go :: Natural -> Set DiagnosticId -> SomeDiagnostic -> [SomeDiagnostic]
    go 0 _ _ = []
    go depth visited (SomeDiagnostic e) =
      case diagnosticCause e of
        Nothing -> []
        Just c@(SomeDiagnostic ce) ->
          case diagnosticId ce of
            Just i | i `Set.member` visited -> []
            mId -> c : go (depth - 1) (insMaybe mId visited) c
    insMaybe mId v = maybe v (`Set.insert` v) mId
