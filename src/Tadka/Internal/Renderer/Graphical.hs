{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Graphical report handler: header, gutter/snippet
-- layout with Unicode-width-correct carets, per-label underline cycling, stale
-- labels, help/see lines, and related-chain nesting via the shared related walk.
--
-- Every line is a @'Doc' 'Ann'@ whose styled pieces carry annotations
-- ('AnnSeverity', 'AnnSecondary', 'AnnLink', ...); no colour and no escape
-- sequence is baked into the text. "Tadka.Internal.Output" turns the
-- annotations into ANSI styling, OSC 8 links or plain markers at one boundary.
-- Under 'ColorNever' each label's underline uses a distinct cycling character
-- (@^@ \/ @~@ \/ @-@); under a colour mode the character is @^@ and the palette
-- (see 'labelStyle') distinguishes labels. Column maths go through
-- "Tadka.Internal.Width", so combining marks, East-Asian-width, and emoji are
-- accounted for. The @= see:@ line's URL is annotated as a link when
-- 'HyperlinkMode' allows it (see 'linkDoc'), independently of colour.
--
-- No compatibility guarantee.
module Tadka.Internal.Renderer.Graphical
  ( GraphicalOptions (..)
  , graphicalOptions
  , renderGraphical
    -- * Layout internals (exposed for property tests)
  , caretLayout
  , labelStyle
  , caretGlyph
  ) where

import qualified Data.IntMap.Strict            as IM
import qualified Data.IntSet                   as IS
import           Data.List                     (intercalate, intersperse, mapAccumL)
import           Data.List.NonEmpty            (NonEmpty (..))
import qualified Data.List.NonEmpty            as NE
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import           Numeric.Natural               (Natural)
import           Prettyprinter                 (Doc, LayoutOptions (..),
                                                PageWidth (Unbounded), annotate,
                                                hardline, layoutPretty, pretty)
import           Prettyprinter.Render.Terminal (AnsiStyle)
import           Prettyprinter.Render.Util.SimpleDocTree (SimpleDocTree (..), treeForm)

import           Tadka.Internal.Ann            (Ann (..))
import           Tadka.Internal.Config         (CauseDetail (..), ColorMode (..),
                                                Highlighter, HyperlinkMode (..),
                                                UnicodeMode (..), unTabWidth, configCauseDetail,
                                                configColorMode, configContextLines,
                                                configHighlighter, configHyperlinkMode,
                                                configPalette, configRelatedDepth,
                                                configRelatedNodeLimit,
                                                configTabWidth, configUnicodeMode)
import           Tadka.Internal.Context        (Context, LabelKind (..),
                                                LabelState (..), Labeled (..),
                                                SourceGroup (..), contextSourceGroups)
import           Tadka.Internal.Highlight      (applyHighlighter, highlightLine)
import           Tadka.Internal.Output         (labelStyle)
import           Tadka.Internal.Terminal       (ResolvedConfig, resolvedConfig)
import           Tadka.Internal.Sanitize       (escapeInline, neutraliseLeafChar,
                                                neutraliseSourceText)
import           Tadka.Internal.SourceCode     (SourceCode (..))
import           Tadka.Internal.Renderer.LinePlan (PlanEntry (..), planLines)
import           Tadka.Internal.Renderer.Layout   (CellKind (..), assignLanes,
                                                   cellAt, laneCount)
import           Tadka.Internal.Diagnostic     (Diagnostic (..), SomeDiagnostic (..))
import           Tadka.Internal.Related        (RelatedTree (..), TerminationReason (..),
                                                walkCauses, walkRelatedLimited)
import           Tadka.Internal.Span           (LineCol (..), ResolvedSpan, resolvedEnd,
                                                resolvedStart, spanLength)
import           Tadka.Internal.Types          (DiagnosticCode,
                                                Severity (..), SeverityLabels (..),
                                                Url, isWebUrl, severityLabels,
                                                unDiagnosticCode, unLength, unUrl)
import           Tadka.Internal.Width          (displayColumnAt, expandTabs)

-- | Resolved settings the graphical handler renders from (populated only by
-- @selectRenderer@).
data GraphicalOptions = GraphicalOptions
  { goColorMode     :: ColorMode
  , goUnicodeMode   :: UnicodeMode
  , goHyperlinkMode :: HyperlinkMode
  , goPalette       :: NonEmpty AnsiStyle
  , goRelatedDepth  :: Natural
  , goRelatedNodeLimit :: Natural
  , goTabWidth      :: Int
  , goContextLines  :: Maybe Int
  , goCauseDetail   :: CauseDetail
  , goHighlighter   :: Maybe Highlighter
  }
  deriving (Eq, Show)

-- | The graphical handler's settings, read from a 'ResolvedConfig': its colour,
-- Unicode and hyperlink modes are decided, so none of them is @Auto@. This is the
-- one place a 'GraphicalOptions' is built, so a new option is added here and
-- nowhere else.
graphicalOptions :: ResolvedConfig -> GraphicalOptions
graphicalOptions rc = GraphicalOptions
  { goColorMode     = configColorMode cfg
  , goUnicodeMode   = configUnicodeMode cfg
  , goHyperlinkMode = configHyperlinkMode cfg
  , goPalette       = configPalette cfg
  , goRelatedDepth  = configRelatedDepth cfg
  , goRelatedNodeLimit = configRelatedNodeLimit cfg
  , goTabWidth      = unTabWidth (configTabWidth cfg)
  , goContextLines  = clampToInt <$> configContextLines cfg
  , goCauseDetail   = configCauseDetail cfg
  , goHighlighter   = configHighlighter cfg
  }
  where cfg = resolvedConfig rc

-- | How many lines of a source are worth showing as context.
--
-- A source that ends with a newline has a final, empty "line" that no editor
-- numbers, and showing it as context (when context lines are on) displays a
-- blank line that is not there. It is shown only when a label actually points
-- at it, as for an "unexpected end of input" label at the very end of the text.
displayableLineCount :: SourceCode s => s -> [Int] -> Int
displayableLineCount src anchors
  | total > 1 && lastIsEmpty && all (< total) anchors = total - 1
  | otherwise                                          = total
  where
    total       = scLineCount src
    lastIsEmpty = case scLines src (total, total) of
      [(_, t)] -> T.null t
      _        -> False

-- | Box-drawing glyph set, selected by 'UnicodeMode'.
data Glyphs = Glyphs
  { gRail   :: Text   -- ^ vertical rail
  , gCorner :: Text   -- ^ top-left corner of the location line
  , gDash   :: Text   -- ^ horizontal dash following the corner
  , gEmDash :: Text   -- ^ em-dash used in prose separators
  , gVellip :: Text   -- ^ vertical ellipsis marking elided lines
  , gMLopen  :: Char  -- ^ multi-line span opening corner
  , gMLthru  :: Char  -- ^ multi-line span continuation
  , gMLclose :: Char  -- ^ multi-line span closing corner
  }

glyphsFor :: UnicodeMode -> Glyphs
glyphsFor UnicodeAscii = Glyphs "|" "+" "-" "-" "..." '/' '|' '\\'
glyphsFor _            = Glyphs "\x2502" "\x250C" "\x2500" "\x2014" "\x22EE" '\x256D' '\x2502' '\x2570'  -- │ ┌ ─ — ⋮ ╭ │ ╰

-- | A line of the report: a document whose styled pieces are annotated.
type Line = Doc Ann

-- | @n@ spaces.
sp :: Int -> Line
sp n = pretty (T.replicate n " ")

-- | A message, label or help text as a single, inert line: every text leaf is
-- neutralised (a newline or a hostile character becomes a space) before it is
-- embedded, so attacker-controlled text can neither break the caret and gutter
-- layout nor start an escape sequence. A line break in the document is
-- neutralised too, so the result is always a single line. Annotations are kept.
msgDoc :: Doc Ann -> Line
msgDoc = fromTree . treeForm . layoutPretty (LayoutOptions Unbounded)
  where
    fromTree :: SimpleDocTree Ann -> Line
    fromTree STEmpty        = mempty
    fromTree (STChar c)     = pretty (T.singleton (neutraliseLeafChar c))
    fromTree (STText _ t)   = pretty (T.map neutraliseLeafChar t)
    fromTree (STLine n)     = sp (n + 1)   -- a line break is neutralised like any other leaf: it becomes a space
    fromTree (STAnn a t)    = annotate a (fromTree t)
    fromTree (STConcat ts)  = foldMap fromTree ts

-- | A URL as it is shown: a link when hyperlinks are on and the URL is a web
-- URL, plain text otherwise. Takes a 'Url', never raw 'Text', so only an
-- already-validated value (one that passed 'Tadka.Internal.Types.mkUrl''s
-- absolute-URI check) is ever made a link. 'Network.URI.parseAbsoluteURI''s
-- RFC 3986 grammar has no production admitting a control character, so a
-- 'Url''s text can never contain the ESC byte that starts or forges a terminal
-- escape sequence; the escape is written by "Tadka.Internal.Output", by
-- construction rather than by a runtime check.
linkDoc :: GraphicalOptions -> Url -> Line
linkDoc opts u
  | goHyperlinkMode opts == HyperlinkAlways && isWebUrl u = annotate (AnnLink u) (pretty (unUrl u))
  | otherwise                                             = pretty (unUrl u)

-- | The annotation of a label's marker: primary labels take the severity's
-- colour, secondary labels the palette entry at their index.
labelRole :: Severity -> LabelKind -> Int -> Ann
labelRole sev Primary   _ = AnnSeverity sev
labelRole _   Secondary i = AnnSecondary i

-- | The underline character for a label of kind @k@, at rank @r@ among labels
-- sharing that kind (0-based, in the diagnostic's original label order; see
-- 'kindRank'). Under any colour mode the glyph is always @^@ — colour
-- ('labelDisplayStyle' / 'severityStyle') is what distinguishes labels there.
-- Under 'ColorNever', rank 0 keeps each kind's conventional anchor (@^@ for
-- 'Primary', @-@ for 'Secondary', matching every existing golden fixture); a
-- second or later label of the same kind cycles through @~@ (and, if a third
-- ever appears, @=@) so it's never confused with its rank-0 sibling.
caretGlyph :: ColorMode -> LabelKind -> Int -> Char
caretGlyph ColorNever Primary   r = cyclePick ('^' :| "~=") r
caretGlyph ColorNever Secondary r = cyclePick ('-' :| "~=") r
caretGlyph _          _         _ = '^'

-- | Total cycling by index, shared by 'caretGlyph' and 'labelStyle': drop-then
-- -pattern-match rather than @(!!)@, so wraparound needs no partial indexing
-- and the empty-list case is a documented unreachable, not a real branch.
cyclePick :: NonEmpty a -> Int -> a
cyclePick xs i =
  case drop (i `mod` NE.length xs) (NE.toList xs) of
    (x : _) -> x
    []      -> NE.head xs  -- unreachable: 0 <= i `mod` n < n

-- | 0-based rank of each label among labels sharing its 'LabelKind', in
-- original document order — "how many earlier labels share this one's kind".
kindRank :: [LabelKind] -> [Int]
kindRank = snd . mapAccumL step (0, 0)
  where
    step (nP, nS) Primary   = ((nP + 1, nS), nP)
    step (nP, nS) Secondary = ((nP, nS + 1), nS)

-- | Given a source line, a 1-based start column, and a character length,
-- compute @(displayColumnsBefore, caretWidth)@ using display widths. Both are
-- non-negative and @caretWidth >= 1@, so a caret can never sit at a negative
-- offset nor collapse to nothing.
-- | Given a tab width, a source line, a 1-based start column, and a character
-- length, compute @(displayColumnsBefore, caretWidth)@ using tab-aware display
-- columns. Both are non-negative and @caretWidth >= 1@; @displayColumnsBefore@
-- equals the display width of the tab-expanded source preceding the span, so
-- the caret can never sit at a negative offset, collapse to nothing, nor drift
-- out of alignment with a tab-indented source line.
caretLayout :: Int -> Text -> Int -> Int -> (Int, Int)
caretLayout tw srcLine startCol len = (dispStart, caretWidth)
  where
    dispStart  = displayColumnAt tw srcLine (max 0 (startCol - 1))
    dispEnd    = displayColumnAt tw srcLine (max 0 (startCol - 1) + max 0 len)
    caretWidth = max 1 (dispEnd - dispStart)

-- | Render a diagnostic to a graphical report 'Doc'.
renderGraphical :: Diagnostic e => GraphicalOptions -> e -> Doc Ann
renderGraphical opts e =
  mconcat (intersperse hardline (renderRoot opts (SomeDiagnostic e)))

-- Whole-report line list for the top-level diagnostic.
renderRoot :: GraphicalOptions -> SomeDiagnostic -> [Line]
renderRoot opts sd@(SomeDiagnostic e) =
     header : snip ++ sep ++ trailer
  where
    glyphs   = glyphsFor (goUnicodeMode opts)
    cmode    = goColorMode opts
    gw       = gutterWidth (context e)
    eqIndent = sp (gw + 1)
    header   = headerLine (severity e) (code e) (msgDoc (message e))
    snip     = snippetLines glyphs (severity e) cmode (goHighlighter opts) (goTabWidth opts) (goContextLines opts) gw (context e)
    trailer  = helpSeeLines gw (fmap msgDoc (help e))
                 (fmap (linkDoc opts) (url e))
                 ++ causeLinesFor opts (goCauseDetail opts) glyphs eqIndent sd
                 ++ relatedForest opts glyphs gw eqIndent (walkRelatedOf opts sd)
    sep      = [sp (gw + 1) <> pretty (gRail glyphs) | not (null snip) && not (null trailer)]

-- | The "= caused by: ..." lines for a diagnostic's own 'diagnosticCause'
-- chain, indented to the given column, at the given level of detail.
--
-- 'CauseSummary' renders each cause as one line: its code and message.
-- 'CauseFull' also gives each cause its own snippet, help\/see lines and
-- related forest, nested one level deeper per cause.
--
-- Only the diagnostic being reported gets 'CauseFull' (see 'renderRoot').
-- Every related diagnostic's causes, at any depth, are summaries
-- ('relatedChild' passes 'CauseSummary'). That keeps the work bounded by
-- construction: the cause chain is cut at the related-depth limit, each
-- related forest is a depth-limited tree, and the two never feed each other.
-- (Letting related diagnostics expand their causes in full, and those causes
-- their related diagnostics, terminates only through a depth counter, and on a
-- structure with no 'diagnosticId's to cut it short, such as a cycle, renders
-- on the order of @limit ^ limit@ lines.)
causeLinesFor :: GraphicalOptions -> CauseDetail -> Glyphs -> Line -> SomeDiagnostic -> [Line]
causeLinesFor opts detail glyphs indent sd = case detail of
  CauseFull    -> causeChain indent chain
  CauseSummary -> [ indent <> "= caused by: " <> summaryOf glyphs c | c <- chain ]
  where
    chain = walkCauses (goRelatedDepth opts) sd
    cmode = goColorMode opts

    nest :: Line
    nest = "  "

    causeChain :: Line -> [SomeDiagnostic] -> [Line]
    causeChain _ [] = []
    causeChain ind (c@(SomeDiagnostic ce) : rest) =
      (ind <> "= caused by: " <> summaryOf glyphs c)
        : map (nest <>) (ownSnippet ++ ownHelpSee ++ ownSep ++ ownRelated ++ ownRest)
      where
        ownGw      = gutterWidth (context ce)
        ownIndent  = sp (ownGw + 1)
        ownSnippet = snippetLines glyphs (severity ce) cmode (goHighlighter opts)
                       (goTabWidth opts) (goContextLines opts) ownGw (context ce)
        ownHelpSee = helpSeeLines ownGw (fmap msgDoc (help ce))
                       (fmap (linkDoc opts) (url ce))
        ownRelated = relatedForest opts glyphs ownGw ownIndent
                       (walkRelatedOf opts c)
        ownRest    = causeChain ownIndent rest
        ownSep     = [ ownIndent <> pretty (gRail glyphs)
                     | not (null ownSnippet) && not (null (ownHelpSee ++ ownRelated ++ ownRest)) ]

-- === Header ===============================================================

headerLine :: Severity -> Maybe DiagnosticCode -> Line -> Line
headerLine sev mcode msg =
  annotate (AnnSeverity sev) (pretty (word <> codePart <> ":")) <> " " <> msg
  where
    word     = T.takeWhile (/= ':') (severityGraphicalHeader (severityLabels sev))
    codePart = maybe "" (\c -> "[" <> unDiagnosticCode c <> "]") mcode

-- === Snippet ==============================================================

-- Width of the line-number gutter: enough for the largest displayed line
-- number across every source group (one shared width keeps the
-- gutter, and everything indented to it -- help/see/related lines -- aligned
-- across a multi-file report), or 1 when there are no resolved labels
-- anywhere. A one-group context yields exactly the width it always did.
gutterWidth :: Context -> Int
gutterWidth ctx = length (show (foldr max 1 (concatMap okEndLines (contextSourceGroups ctx))))
  where
    okEndLines (SourceGroup _ lbls) =
      [ lcLine (resolvedEnd rs) | Labeled (LabelOk rs) _ _ <- NE.toList lbls ]

-- | One graphical block (location line, gutter, source, carets) per source
-- group, in group order, separated by a lone rail line -- the same
-- separator convention 'relatedChild' already uses between a nested
-- diagnostic's own snippet and its related forest. A one-group context (the
-- only shape v1 ever produced before multi-source contexts) yields exactly the single
-- block 'groupSnippetLines' always produced, with no separator: this is a
-- strict generalisation, not a different rendering for the case that already
-- worked.
snippetLines
  :: Glyphs -> Severity -> ColorMode -> Maybe Highlighter -> Int -> Maybe Int
  -> Int -> Context -> [Line]
snippetLines glyphs sev cmode hl tabW ctxLines gw ctx =
  intercalate [groupSep] (map (groupSnippetLines glyphs sev cmode hl tabW ctxLines gw)
                              (contextSourceGroups ctx))
  where
    groupSep = sp (gw + 1) <> pretty (gRail glyphs)

groupSnippetLines
  :: Glyphs -> Severity -> ColorMode -> Maybe Highlighter -> Int -> Maybe Int
  -> Int -> SourceGroup -> [Line]
groupSnippetLines glyphs sev cmode hl tabW ctxLines gw (SourceGroup src labels) =
  [locationLine, railBlank] ++ body
  where
    -- Highlighting is only meaningful under colour; under 'ColorNever' the
    -- highlighter is not run at all, so plain-text output is unchanged. The
    -- highlighter sees exactly the text this renderer would print (control
    -- characters replaced, tabs expanded), and 'highlightLine' only accepts
    -- its answer for a line if it is that same text plus SGR colour codes.
    effHl = case cmode of
      ColorNever -> Nothing
      _          -> hl
    plainLines = [ expandTabs tabW (sanitizeLine t) | (_, t) <- scLines src (1, scLineCount src) ]
    mHighlighted = effHl >>= \h -> applyHighlighter h (scName src) plainLines
    indexed = zip [0 ..] (NE.toList labels)
    -- Per-kind rank (0-based, "how many earlier labels share this one's
    -- kind"), computed once over the OK labels in original document order and
    -- zipped alongside the global index @i@. @i@ still drives colour cycling
    -- (labelDisplayStyle / mlSuffix, a separate and already-correct
    -- mechanism); @rank@ drives only the ColorNever glyph (caretGlyph).
    okLabelKinds = [ k | (_, Labeled (LabelOk _) k _) <- indexed ]
    ranks        = kindRank okLabelKinds
    oks   = [ (i, rs, k, rank, msgDoc <$> txt)
            | ((i, Labeled (LabelOk rs) k txt), rank) <- zip indexed ranks ]
    stale = [ ()                      |     Labeled (LabelStale _) _ _   <- map snd indexed ]

    railIndent = sp (gw + 1)
    railBlank  = railIndent <> pretty (gRail glyphs)
    locationLine = railIndent <> pretty (gCorner glyphs) <> pretty (gDash glyphs) <> " " <> pretty locText
    -- The source name is untrusted display text (a POSIX file name may
    -- contain any byte but '/' and NUL), so it is escaped, visibly, here.
    shownName = escapeInline (scName src)
    locText = maybe shownName posText locRs
    posText rs = shownName
                   <> ":" <> tshow (lcLine (resolvedStart rs))
                   <> ":" <> tshow (lcColumn (resolvedStart rs))
    locRs = case [ rs | (_, rs, Primary, _, _) <- oks ] of
      (rs:_) -> Just rs
      []     -> case oks of ((_, rs, _, _, _):_) -> Just rs; _ -> Nothing

    -- Multi-line spans get connector lanes; single-line labels get carets.
    startLineOf rs = lcLine (resolvedStart rs)
    endLineOf   rs = lcLine (resolvedEnd rs)
    isMulti     rs = startLineOf rs < endLineOf rs
    multis = [ (startLineOf rs, endLineOf rs, k, txt) | (_, rs, k, _, txt) <- oks, isMulti rs ]
    laneAssign = assignLanes [ (s, e) | (s, e, _, _) <- multis ]
    nLanes = laneCount laneAssign
    laneInfo = zipWith (\(lane, iv) (_, _, k, txt) -> (lane, iv, k, txt)) laneAssign multis
    gsep = if nLanes > 0 then T.singleton ' ' else T.empty
    laneIvAt lane l = case [ iv | (lane', iv@(s, e), _, _) <- laneInfo
                                , lane' == lane, s <= l, l <= e ] of
      (iv : _) -> Just iv
      []       -> Nothing
    glyphOfCell Open    = gMLopen glyphs
    glyphOfCell Through = gMLthru glyphs
    glyphOfCell Close   = gMLclose glyphs
    glyphOfCell Blank   = ' '
    srcGutter l = if nLanes == 0 then T.empty
                  else T.pack [ maybe ' ' (\iv -> glyphOfCell (cellAt iv l)) (laneIvAt lane l)
                              | lane <- [0 .. nLanes - 1] ] <> gsep
    contBelow lane l = case laneIvAt lane l of
      Just (s, e) -> s <= l && l < e
      Nothing     -> False
    caretGutter l = if nLanes == 0 then T.empty
                    else T.pack [ if contBelow lane l then gMLthru glyphs else ' '
                                | lane <- [0 .. nLanes - 1] ] <> gsep
    mlSuffix l = mconcat
      [ "  " <> annotate (labelRole sev k lane) t
      | (lane, (_, e), k, mt) <- laneInfo, e == l, Just t <- [mt] ]

    body = okBlock ++ staleBlock
    okBlock = case [ startLineOf rs | (_, rs, _, _, _) <- oks ]
                    ++ [ endLineOf rs | (_, rs, _, _, _) <- oks, isMulti rs ] of
      []       -> []
      (s : ss) -> concatMap (renderEntry win) plan
        where plan   = planLines ctxLines (displayableLineCount src (s : ss)) (s : ss)
              showns = [ l | ShowLine l <- plan ]
              -- Fetch only the lines the plan shows, as a few contiguous
              -- windows: a plan that elides the middle of a long file must
              -- not materialise the middle.
              win    = IM.fromList (concat [ scLines src r | r <- lineRuns showns ])
    renderEntry _   (ElideLines _) = [railIndent <> pretty (gVellip glyphs)]
    renderEntry win (ShowLine l)   = lineWithCarets win l
    lineWithCarets win l = numbered : caretsHere
      where
        srcLine   = sanitizeLine (lineLookup win l)
        plainSrc  = expandTabs tabW srcLine
        highlit   = highlightLine mHighlighted l plainSrc
        -- A highlighted line is marked, so a consumer that is not a terminal
        -- can strip the highlighter's own escapes; an unhighlighted one is not.
        displayed | highlit == plainSrc = pretty plainSrc
                  | otherwise           = annotate AnnHighlighted (pretty highlit)
        numbered  = pretty (T.justifyRight gw ' ' (tshow l)) <> " " <> pretty (gRail glyphs) <> " "
                     <> pretty (srcGutter l) <> displayed <> mlSuffix l
        caretsHere =
          [ caretLine l i rs k rank txt srcLine
          | (i, rs, k, rank, txt) <- oks, not (isMulti rs), startLineOf rs == l ]
    caretLine l i rs k rank txt srcLine =
      railIndent <> pretty (gRail glyphs) <> " " <> pretty (caretGutter l)
        <> sp dispStart
        <> annotate (labelRole sev k i)
             (pretty (T.replicate cw (T.singleton (caretGlyph cmode k rank))) <> maybe mempty (" " <>) txt)
      where
        (dispStart, cw) = caretLayout tabW srcLine (lcColumn (resolvedStart rs))
                                      (spanCharLen rs)

    staleBlock =
      [ railIndent <> pretty (gRail glyphs) <> " (span unavailable "
          <> pretty (gEmDash glyphs) <> " source no longer matches at this position)"
      | _ <- stale ]

spanCharLen :: ResolvedSpan -> Int
spanCharLen = unLength . spanLength

-- === Help / See ===========================================================

helpSeeLines :: Int -> Maybe Line -> Maybe Line -> [Line]
helpSeeLines gw mhelp murl =
     [ eqIndent <> "= help: " <> h | Just h <- [mhelp] ]
  ++ [ eqIndent <> "= see: "  <> u | Just u <- [murl] ]
  where eqIndent = sp (gw + 1)

-- === Related nesting ======================================================

-- Render the related section under a parent, given the parent's eq-line indent.
relatedForest :: GraphicalOptions -> Glyphs -> Int -> Line -> RelatedTree -> [Line]
relatedForest opts glyphs _gw indent (RelatedTree parentDiag children term) =
     concatMap (relatedChild opts glyphs indent) children
  ++ depthNote
  where
    depthNote = case term of
      DepthTruncated ->
        [indent <> "= related: (" <> pretty (tshow (numRelated parentDiag))
                <> " more related diagnostics omitted)"]
      BudgetTruncated ->
        [indent <> "= related: (further related diagnostics omitted)"]
      _ -> []

-- | The related walk, with the configured depth and node limits.
walkRelatedOf :: GraphicalOptions -> SomeDiagnostic -> RelatedTree
walkRelatedOf opts = walkRelatedLimited (goRelatedDepth opts) (goRelatedNodeLimit opts)

relatedChild :: GraphicalOptions -> Glyphs -> Line -> RelatedTree -> [Line]
relatedChild opts glyphs indent node@(RelatedTree childDiag _ term) =
  case term of
    CycleOmitted -> [indent <> "= related: (cycle omitted)"]
    _ ->
        (indent <> "= related: " <> summaryOf glyphs childDiag)
      : map (nest <>) (childSnippet ++ childSep ++ childCauses ++ childRelated)
  where
    nest        = "  " :: Line
    childGw     = withDiag childDiag (gutterWidth . context)
    childIndent = sp (childGw + 1)
    childSnippet = withDiag childDiag
      (\ce -> snippetLines glyphs (severity ce) (goColorMode opts) (goHighlighter opts) (goTabWidth opts) (goContextLines opts) childGw (context ce))
    -- Same call, same shape, as 'renderRoot': a related diagnostic's own
    -- "caused by" chain renders exactly as the root's would, just nested.
    childCauses  = causeLinesFor opts CauseSummary glyphs childIndent childDiag
    childRelated = relatedForest opts glyphs childGw childIndent node
    childSep     = [childIndent <> pretty (gRail glyphs)
                   | not (null childSnippet) && not (null (childCauses ++ childRelated))]

summaryOf :: Glyphs -> SomeDiagnostic -> Line
summaryOf glyphs (SomeDiagnostic e) =
  case code e of
    Just c  -> pretty (unDiagnosticCode c) <> " " <> pretty (gEmDash glyphs) <> " " <> msg
    Nothing -> msg
  where msg = msgDoc (message e)

numRelated :: SomeDiagnostic -> Int
numRelated (SomeDiagnostic e) = length (related e)

-- Apply a function that needs the concrete diagnostic behind a 'SomeDiagnostic'.
withDiag :: SomeDiagnostic -> (forall e. Diagnostic e => e -> a) -> a
withDiag (SomeDiagnostic e) f = f e

-- === Small helpers ========================================================

-- | Neutralise every hostile character in a source line (control characters,
-- bidirectional formatting characters, line and paragraph separators) so
-- attacker-controlled source can neither inject terminal escape sequences nor
-- reorder what the reader sees. One for one, and every replacement is width 1,
-- so caret columns are unmoved. A tab is kept: 'expandTabs' handles it.
sanitizeLine :: Text -> Text
sanitizeLine = neutraliseSourceText

-- | A 'Natural' as an 'Int', saturating: a context count beyond @maxBound@
-- shows everything either way.
clampToInt :: Natural -> Int
clampToInt n = fromIntegral (min n (fromIntegral (maxBound :: Int)))

-- | Text of line @n@ within a fetched window, or @""@ if absent. Total.
lineLookup :: IM.IntMap Text -> Int -> Text
lineLookup win n = IM.findWithDefault "" n win

-- | The inclusive @(first, last)@ windows that cover exactly the given line
-- numbers: sorted, de-duplicated, with consecutive numbers merged.
lineRuns :: [Int] -> [(Int, Int)]
lineRuns = foldr step [] . IS.toAscList . IS.fromList
  where
    step l ((a, b) : rest) | l + 1 == a = (l, b) : rest
    step l acc                          = (l, l) : acc

tshow :: Show a => a -> Text
tshow = T.pack . show
