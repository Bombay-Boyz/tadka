{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}

-- | Graphical report handler: header, gutter/snippet
-- layout with Unicode-width-correct carets, per-label underline cycling, stale
-- labels, help/see lines, and related-chain nesting via the shared related walk.
--
-- The layout is built as explicit 'Text' lines (for exact column control) then
-- wrapped in 'pretty'. Under 'ColorNever' each label's underline uses a
-- distinct cycling character (@^@ \/ @~@ \/ @-@); under a colour mode the
-- character is @^@ and the palette (see 'labelStyle') distinguishes labels via
-- ANSI at the terminal boundary. Column maths go through
-- "Tadka.Internal.Width", so combining marks, East-Asian-width, and emoji are
-- accounted for. The @= see:@ line's URL is wrapped in an OSC 8 hyperlink
-- escape when 'HyperlinkMode' allows it (see 'hyperlink'), independently of
-- colour.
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
import           Data.List                     (intercalate, mapAccumL)
import           Data.List.NonEmpty            (NonEmpty (..))
import qualified Data.List.NonEmpty            as NE
import           Data.Text                     (Text)
import qualified Data.Text                     as T
import           Numeric.Natural               (Natural)
import           Prettyprinter                 (Doc, LayoutOptions (..),
                                                PageWidth (Unbounded), annotate,
                                                layoutPretty, pretty)
import           Prettyprinter.Render.Terminal (AnsiStyle, Color (..), bold, color)
import qualified Prettyprinter.Render.Terminal as Term
import           Prettyprinter.Render.Util.SimpleDocTree (renderSimplyDecorated, treeForm)

import           Tadka.Internal.Ann            (Ann (..))
import           Tadka.Internal.Config         (CauseDetail (..), ColorMode (..), Config,
                                                Highlighter, HyperlinkMode (..),
                                                UnicodeMode (..), configCauseDetail,
                                                configColorMode, configContextLines,
                                                configHighlighter, configHyperlinkMode,
                                                configPalette, configRelatedDepth,
                                                configRelatedNodeLimit,
                                                configTabWidth, configUnicodeMode)
import           Tadka.Internal.Context        (Context, LabelKind (..),
                                                LabelState (..), Labeled (..),
                                                SourceGroup (..), contextSourceGroups)
import           Tadka.Internal.Highlight      (applyHighlighter, highlightLine)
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

-- | The graphical handler's settings, read from a 'Config' whose terminal
-- capabilities are already resolved (no @Auto@ modes left). This is the one
-- place a 'GraphicalOptions' is built, so a new option is added here and
-- nowhere else.
graphicalOptions :: Config -> GraphicalOptions
graphicalOptions cfg = GraphicalOptions
  { goColorMode     = configColorMode cfg
  , goUnicodeMode   = configUnicodeMode cfg
  , goHyperlinkMode = configHyperlinkMode cfg
  , goPalette       = configPalette cfg
  , goRelatedDepth  = configRelatedDepth cfg
  , goRelatedNodeLimit = configRelatedNodeLimit cfg
  , goTabWidth      = configTabWidth cfg
  , goContextLines  = configContextLines cfg
  , goCauseDetail   = configCauseDetail cfg
  , goHighlighter   = configHighlighter cfg
  }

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

-- | Wrap text in the ANSI escapes for a style, unless colour is off. Uses the
-- terminal renderer so the escapes are correct; under 'ColorNever' the text is
-- returned untouched (so plain output — all golden fixtures — carries no ANSI).
colorize :: ColorMode -> AnsiStyle -> Text -> Text
colorize ColorNever _ t = t
colorize _ style t =
  Term.renderStrict (layoutPretty (LayoutOptions Unbounded) (annotate style (pretty t)))

-- | Wrap already-displayed text in an OSC 8 terminal-hyperlink escape pointing
-- at @url@, unless hyperlinks are off. Mirrors 'colorize': 'HyperlinkNever'
-- returns the text untouched (so plain output — every existing golden fixture
-- — carries no escape), any other mode wraps it.
--
-- Takes a 'Url', never raw 'Text', so only an already-validated value — one
-- that has passed 'Tadka.Internal.Types.mkUrl''s absolute-URI check — can ever
-- be interpolated into the escape. 'mkUrl' delegates to
-- 'Network.URI.parseAbsoluteURI', whose RFC 3986 grammar has no production
-- admitting a raw control character, so a 'Url''s text can never itself
-- contain the ESC byte that starts (or forges) a terminal escape sequence:
-- this wrap is injection-safe without any extra stripping here, by
-- construction rather than by runtime check.
hyperlink :: HyperlinkMode -> Url -> Text -> Text
hyperlink HyperlinkNever _ label  = label
hyperlink _              u label
  -- Only a web URL becomes a clickable link: a terminal that follows OSC 8
  -- links may act on @file:@ or a custom scheme, so those print as plain text.
  | not (isWebUrl u)              = label
  | otherwise                     = oscLinkStart u <> label <> oscLinkEnd

-- | The OSC 8 "open link" escape for a URL: empty params, the URL, then the
-- string terminator (see 'oscStringTerminator').
oscLinkStart :: Url -> Text
oscLinkStart u = "\ESC]8;;" <> unUrl u <> oscStringTerminator

-- | The OSC 8 "close link" escape: the same shape with an empty URL, the
-- terminal-side convention every OSC 8 implementation shares for ending the
-- link that the most recent 'oscLinkStart' opened.
oscLinkEnd :: Text
oscLinkEnd = "\ESC]8;;" <> oscStringTerminator

-- | The string terminator (@ST@, @ESC \\@) that ends an OSC escape sequence.
-- Preferred over the historical BEL (@\\a@) terminator: it is the form every
-- OSC-8-supporting terminal in current use (iTerm2, kitty, VTE-based
-- terminals, Windows Terminal, …) already documents and accepts.
oscStringTerminator :: Text
oscStringTerminator = "\ESC\\"

-- | Header colour by severity (bold + a conventional hue).
severityStyle :: Severity -> AnsiStyle
severityStyle SevError   = color Red    <> bold
severityStyle SevWarning = color Yellow <> bold
severityStyle SevAdvice  = color Blue   <> bold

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

-- | The ANSI style for a label: primary labels take the (bold) severity colour;
-- secondary labels cycle the configured palette by index.
labelDisplayStyle :: Severity -> NonEmpty AnsiStyle -> LabelKind -> Int -> AnsiStyle
labelDisplayStyle sev _       Primary   _ = severityStyle sev
labelDisplayStyle _   palette Secondary i = labelStyle palette i

-- | The palette entry for label index @i@: entry @i `mod` p@ where
-- @p@ is the palette length. Shares 'cyclePick''s cycling logic with
-- 'caretGlyph' — proven once, used twice.
labelStyle :: NonEmpty AnsiStyle -> Int -> AnsiStyle
labelStyle = cyclePick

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
  pretty (T.intercalate "\n" (renderRoot opts (SomeDiagnostic e)))

-- Whole-report line list for the top-level diagnostic.
renderRoot :: GraphicalOptions -> SomeDiagnostic -> [Text]
renderRoot opts sd@(SomeDiagnostic e) =
     header : snip ++ sep ++ trailer
  where
    glyphs   = glyphsFor (goUnicodeMode opts)
    cmode    = goColorMode opts
    gw       = gutterWidth (context e)
    eqIndent = T.replicate (gw + 1) " "
    header   = headerLine cmode (severity e) (code e) (docToStyledText cmode (message e))
    snip     = snippetLines glyphs (severity e) cmode (goHighlighter opts) (goPalette opts) (goTabWidth opts) (goContextLines opts) gw (context e)
    trailer  = helpSeeLines gw (fmap (docToStyledText cmode) (help e))
                 (fmap (\u -> hyperlink (goHyperlinkMode opts) u (unUrl u)) (url e))
                 ++ causeLinesFor opts (goCauseDetail opts) cmode glyphs eqIndent sd
                 ++ relatedForest opts glyphs gw eqIndent (walkRelatedOf opts sd)
    sep      = [T.replicate (gw + 1) " " <> gRail glyphs | not (null snip) && not (null trailer)]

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
causeLinesFor :: GraphicalOptions -> CauseDetail -> ColorMode -> Glyphs -> Text -> SomeDiagnostic -> [Text]
causeLinesFor opts detail cmode glyphs indent sd = case detail of
  CauseFull    -> causeChain indent chain
  CauseSummary -> [ indent <> "= caused by: " <> summaryOf cmode glyphs c | c <- chain ]
  where
    chain = walkCauses (goRelatedDepth opts) sd

    nest :: Text
    nest = "  "

    causeChain :: Text -> [SomeDiagnostic] -> [Text]
    causeChain _ [] = []
    causeChain ind (c@(SomeDiagnostic ce) : rest) =
      (ind <> "= caused by: " <> summaryOf cmode glyphs c)
        : map (nest <>) (ownSnippet ++ ownHelpSee ++ ownSep ++ ownRelated ++ ownRest)
      where
        ownGw      = gutterWidth (context ce)
        ownIndent  = T.replicate (ownGw + 1) " "
        ownSnippet = snippetLines glyphs (severity ce) cmode (goHighlighter opts) (goPalette opts)
                       (goTabWidth opts) (goContextLines opts) ownGw (context ce)
        ownHelpSee = helpSeeLines ownGw (fmap (docToStyledText cmode) (help ce))
                       (fmap (\u -> hyperlink (goHyperlinkMode opts) u (unUrl u)) (url ce))
        ownRelated = relatedForest opts glyphs ownGw ownIndent
                       (walkRelatedOf opts c)
        ownRest    = causeChain ownIndent rest
        ownSep     = [ ownIndent <> gRail glyphs
                     | not (null ownSnippet) && not (null (ownHelpSee ++ ownRelated ++ ownRest)) ]

-- === Header ===============================================================

headerLine :: ColorMode -> Severity -> Maybe DiagnosticCode -> Text -> Text
headerLine cmode sev mcode msg =
  colorize cmode (severityStyle sev) (word <> codePart <> ":") <> " " <> msg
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
  :: Glyphs -> Severity -> ColorMode -> Maybe Highlighter -> NonEmpty AnsiStyle -> Int -> Maybe Int
  -> Int -> Context -> [Text]
snippetLines glyphs sev cmode hl palette tabW ctxLines gw ctx =
  intercalate [groupSep] (map (groupSnippetLines glyphs sev cmode hl palette tabW ctxLines gw)
                              (contextSourceGroups ctx))
  where
    groupSep = T.replicate (gw + 1) " " <> gRail glyphs

groupSnippetLines
  :: Glyphs -> Severity -> ColorMode -> Maybe Highlighter -> NonEmpty AnsiStyle -> Int -> Maybe Int
  -> Int -> SourceGroup -> [Text]
groupSnippetLines glyphs sev cmode hl palette tabW ctxLines gw (SourceGroup src labels) =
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
    oks   = [ (i, rs, k, rank, docToStyledText cmode <$> txt)
            | ((i, Labeled (LabelOk rs) k txt), rank) <- zip indexed ranks ]
    stale = [ ()                      |     Labeled (LabelStale _) _ _   <- map snd indexed ]

    railIndent = T.replicate (gw + 1) " "
    railBlank  = railIndent <> gRail glyphs
    locationLine = railIndent <> gCorner glyphs <> gDash glyphs <> " " <> locText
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
    mlSuffix l = T.concat
      [ "  " <> colorize cmode (labelDisplayStyle sev palette k lane) t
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
    renderEntry _   (ElideLines _) = [railIndent <> gVellip glyphs]
    renderEntry win (ShowLine l)   = lineWithCarets win l
    lineWithCarets win l = numbered : caretsHere
      where
        srcLine   = sanitizeLine (lineLookup win l)
        displayed = highlightLine mHighlighted l (expandTabs tabW srcLine)
        numbered  = T.justifyRight gw ' ' (tshow l) <> " " <> gRail glyphs <> " "
                     <> srcGutter l <> displayed <> mlSuffix l
        caretsHere =
          [ caretLine l i rs k rank txt srcLine
          | (i, rs, k, rank, txt) <- oks, not (isMulti rs), startLineOf rs == l ]
    caretLine l i rs k rank txt srcLine =
      railIndent <> gRail glyphs <> " " <> caretGutter l
        <> T.replicate dispStart " "
        <> colorize cmode (labelDisplayStyle sev palette k i)
             (T.replicate cw (T.singleton (caretGlyph cmode k rank)) <> maybe "" (" " <>) txt)
      where
        (dispStart, cw) = caretLayout tabW srcLine (lcColumn (resolvedStart rs))
                                      (spanCharLen rs)

    staleBlock =
      [ railIndent <> gRail glyphs <> " (span unavailable "
          <> gEmDash glyphs <> " source no longer matches at this position)"
      | _ <- stale ]

spanCharLen :: ResolvedSpan -> Int
spanCharLen = unLength . spanLength

-- === Help / See ===========================================================

helpSeeLines :: Int -> Maybe Text -> Maybe Text -> [Text]
helpSeeLines gw mhelp murl =
     [ eqIndent <> "= help: " <> h | Just h <- [mhelp] ]
  ++ [ eqIndent <> "= see: "  <> u | Just u <- [murl] ]
  where eqIndent = T.replicate (gw + 1) " "

-- === Related nesting ======================================================

-- Render the related section under a parent, given the parent's eq-line indent.
relatedForest :: GraphicalOptions -> Glyphs -> Int -> Text -> RelatedTree -> [Text]
relatedForest opts glyphs _gw indent (RelatedTree parentDiag children term) =
     concatMap (relatedChild opts glyphs indent) children
  ++ depthNote
  where
    depthNote = case term of
      DepthTruncated ->
        [indent <> "= related: (" <> tshow (numRelated parentDiag)
                <> " more related diagnostics omitted)"]
      BudgetTruncated ->
        [indent <> "= related: (further related diagnostics omitted)"]
      _ -> []

-- | The related walk, with the configured depth and node limits.
walkRelatedOf :: GraphicalOptions -> SomeDiagnostic -> RelatedTree
walkRelatedOf opts = walkRelatedLimited (goRelatedDepth opts) (goRelatedNodeLimit opts)

relatedChild :: GraphicalOptions -> Glyphs -> Text -> RelatedTree -> [Text]
relatedChild opts glyphs indent node@(RelatedTree childDiag _ term) =
  case term of
    CycleOmitted -> [indent <> "= related: (cycle omitted)"]
    _ ->
        (indent <> "= related: " <> summaryOf (goColorMode opts) glyphs childDiag)
      : map (nest <>) (childSnippet ++ childSep ++ childCauses ++ childRelated)
  where
    nest        = "  "
    childGw     = withDiag childDiag (gutterWidth . context)
    childIndent = T.replicate (childGw + 1) " "
    childSnippet = withDiag childDiag
      (\ce -> snippetLines glyphs (severity ce) (goColorMode opts) (goHighlighter opts) (goPalette opts) (goTabWidth opts) (goContextLines opts) childGw (context ce))
    -- Same call, same shape, as 'renderRoot': a related diagnostic's own
    -- "caused by" chain renders exactly as the root's would, just nested.
    childCauses  = causeLinesFor opts CauseSummary (goColorMode opts) glyphs childIndent childDiag
    childRelated = relatedForest opts glyphs childGw childIndent node
    childSep     = [childIndent <> gRail glyphs
                   | not (null childSnippet) && not (null (childCauses ++ childRelated))]

summaryOf :: ColorMode -> Glyphs -> SomeDiagnostic -> Text
summaryOf cmode glyphs (SomeDiagnostic e) =
  case code e of
    Just c  -> unDiagnosticCode c <> " " <> gEmDash glyphs <> " " <> msg
    Nothing -> msg
  where msg = docToStyledText cmode (message e)

numRelated :: SomeDiagnostic -> Int
numRelated (SomeDiagnostic e) = length (related e)

-- Apply a function that needs the concrete diagnostic behind a 'SomeDiagnostic'.
withDiag :: SomeDiagnostic -> (forall e. Diagnostic e => e -> a) -> a
withDiag (SomeDiagnostic e) f = f e

-- === Small helpers ========================================================

-- | ANSI style for each semantic annotation, interpreted at the graphical
-- handler's boundary, the one place 'Ann' becomes terminal styling.
toAnsiStyle :: Ann -> AnsiStyle
toAnsiStyle AnnCode     = Term.italicized
toAnsiStyle AnnKeyword  = Term.bold
toAnsiStyle AnnFilename = Term.underlined
toAnsiStyle AnnEmphasis = Term.bold <> Term.italicized

-- | Plain-text fallback marker for an 'Ann' under 'ColorNever', so the
-- information isn't lost in plain-text terminals either. Independent of
-- "Tadka.Internal.Renderer.Narratable"'s @toProseMarker@: each renderer
-- interprets 'Ann' at its own boundary, per Ann.hs's design comment.
plainAnnMarker :: Ann -> Text
plainAnnMarker AnnCode     = "`"
plainAnnMarker AnnFilename = "\""
plainAnnMarker AnnEmphasis = ""
plainAnnMarker AnnKeyword  = ""

-- | Render an annotated 'Doc' for the graphical handler to a single line
-- (embedded newlines are flattened to spaces so they can never break the
-- caret/gutter layout, mirroring miette's multi-line-label robustness fix,
-- #318). Sanitizes each raw text leaf (newlines and other control chars ->
-- space) BEFORE any annotation wrapping is applied, so a colour wrap's own
-- ANSI bytes are never mistaken for content needing sanitization — the bug a
-- naive "docToText but with a different renderer" fix would have
-- reintroduced (see remediation notes, issue #1).
docToStyledText :: ColorMode -> Doc Ann -> Text
docToStyledText cmode =
    renderSimplyDecorated sanitizeLeaf wrap . treeForm . layoutPretty (LayoutOptions Unbounded)
  where
    sanitizeLeaf = T.map neutraliseLeafChar
    wrap ann inner = case cmode of
      ColorNever -> plainAnnMarker ann <> inner <> plainAnnMarker ann
      _          -> colorize cmode (toAnsiStyle ann) inner

-- | Neutralise every hostile character in a source line (control characters,
-- bidirectional formatting characters, line and paragraph separators) so
-- attacker-controlled source can neither inject terminal escape sequences nor
-- reorder what the reader sees. One for one, and every replacement is width 1,
-- so caret columns are unmoved. A tab is kept: 'expandTabs' handles it.
sanitizeLine :: Text -> Text
sanitizeLine = neutraliseSourceText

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
