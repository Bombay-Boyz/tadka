{-# LANGUAGE TemplateHaskellQuotes #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}


module Tadka.Internal.Types
  ( -- * Offsets and lengths
    Offset
  , unOffset
  , mkOffset
  , OffsetError (..)
  , Length
  , unLength
  , mkLength
  , LengthError (..)
    -- * Positions
  , LineCol (..)
    -- * Named source
  , NamedSource
  , sourceName
  , sourceText
  , namedSourceIndex
  , mkNamedSource
  , SourceError (..)
    -- * Diagnostic codes
  , DiagnosticCode
  , unDiagnosticCode
  , mkDiagnosticCode
  , CodeError (..)
    -- * URLs
  , Url
  , unUrl
  , mkUrl
  , UrlError (..)
  , mkWebUrl
  , isWebUrl
  , urlScheme
    -- * Severity
  , Severity (..)
  , SeverityLabels (..)
  , severityLabels
  , severityJsonTag
    -- * Diagnostic identity
  , DiagnosticId
  , unDiagnosticId
  , mkDiagnosticId
    -- * Unsafe constructors (internal; no validation)
  ) where

import           Control.DeepSeq (NFData (..))
import           Language.Haskell.TH.Syntax (Lift (..), unsafeCodeCoerce)
import qualified Language.Haskell.TH.Syntax as TH
import           Data.Char (isAsciiLower, isDigit)
import           Data.Maybe (isJust)
import           Data.Text (Text)
import qualified Data.Text as T
import           Network.URI (parseAbsoluteURI)

import           Tadka.Internal.LineIndex (LineIndex, mkLineIndex)

-- ---------------------------------------------------------------------------
-- Offset / Length
-- ---------------------------------------------------------------------------

-- | A non-negative byte/char offset into a source. Construct via 'mkOffset'.
newtype Offset = Offset Int
  deriving (Eq, Ord, Show)

-- | The offset as a plain 'Int'.
unOffset :: Offset -> Int
unOffset (Offset n) = n

-- | Why 'mkOffset' rejected an input.
newtype OffsetError = NegativeOffset Int
  deriving (Eq, Show)

-- | Build an 'Offset', rejecting negatives.
mkOffset :: Int -> Either OffsetError Offset
mkOffset n
  | n < 0     = Left (NegativeOffset n)
  | otherwise = Right (Offset n)

-- | A non-negative span length. Zero is a valid point span. Construct via
-- 'mkLength'.
newtype Length = Length Int
  deriving (Eq, Ord, Show)

-- | The length as a plain 'Int'.
unLength :: Length -> Int
unLength (Length n) = n

-- | Why 'mkLength' rejected an input.
newtype LengthError = NegativeLength Int
  deriving (Eq, Show)

-- | Build a 'Length', rejecting negatives (zero is allowed).
mkLength :: Int -> Either LengthError Length
mkLength n
  | n < 0     = Left (NegativeLength n)
  | otherwise = Right (Length n)

-- ---------------------------------------------------------------------------
-- LineCol
-- ---------------------------------------------------------------------------

-- | A one-based line and column. Columns count code points from the start of
-- the line.
data LineCol = LineCol
  { lcLine   :: !Int
  , lcColumn :: !Int
  }
  deriving (Eq, Ord, Show)

-- ---------------------------------------------------------------------------
-- NamedSource
-- ---------------------------------------------------------------------------

-- | A named blob of source text. The constructor is not exported; the
-- 'sourceName' / 'sourceText' selectors are read-only. Construct via
-- 'mkNamedSource'.
--
-- A line index is built, lazily, the first time a position or a line is asked
-- for, and shared by every later query, so resolving many spans against one
-- source does not rescan it. Equality compares the name and the text; 'Show'
-- prints the name only, because a source can be large and 'Show' on a
-- diagnostic is for debugging.
data NamedSource = NamedSource
  { sourceName :: !Text   -- ^ the name shown in reports, usually a file path
  , sourceText :: !Text   -- ^ the text that spans index into, in code points
  , nsIndex    :: LineIndex   -- ^ lazy: built on first use
  }

instance Eq NamedSource where
  a == b = sourceName a == sourceName b && sourceText a == sourceText b

instance Show NamedSource where
  showsPrec d ns = showParen (d > 10) $
    showString "NamedSource " . shows (sourceName ns)

-- | The line index of a source (internal; built lazily, once per source).
namedSourceIndex :: NamedSource -> LineIndex
namedSourceIndex = nsIndex

-- | Why 'mkNamedSource' rejected an input.
data SourceError = EmptySourceName
  deriving (Eq, Show)

-- | Build a 'NamedSource'. Rejects an empty name; empty /content/ is
-- legitimate (an empty file is a real thing to point at).
mkNamedSource :: Text -> Text -> Either SourceError NamedSource
mkNamedSource name txt
  | T.null name = Left EmptySourceName
  | otherwise   = Right (NamedSource name txt (mkLineIndex txt))

-- ---------------------------------------------------------------------------
-- DiagnosticCode
-- ---------------------------------------------------------------------------

-- | A validated diagnostic code such as @tadka::E0001@. Construct via
-- 'mkDiagnosticCode'. A code in a @deriveDiagnostic@ spec is validated when the
-- splice runs and lifted from the validated value, so no unchecked constructor
-- exists.
newtype DiagnosticCode = DiagnosticCode Text
  deriving (Eq, Ord, Show)

-- | The code as text, for example @"tadka::E0001"@.
unDiagnosticCode :: DiagnosticCode -> Text
unDiagnosticCode (DiagnosticCode t) = t

-- | Why 'mkDiagnosticCode' rejected an input.
data CodeError
  = EmptyCode
  | MalformedCode Text
  deriving (Eq, Show)

-- | Build a 'DiagnosticCode', enforcing the grammar
-- @^[a-z][a-z0-9_]*::E[0-9]{4,}$@.
mkDiagnosticCode :: Text -> Either CodeError DiagnosticCode
mkDiagnosticCode t
  | T.null t              = Left EmptyCode
  | matchesCodeGrammar t  = Right (DiagnosticCode t)
  | otherwise             = Left (MalformedCode t)

-- | @^[a-z][a-z0-9_]*::E[0-9]{4,}$@ without a regex dependency.
matchesCodeGrammar :: Text -> Bool
matchesCodeGrammar t =
  case T.stripPrefix "::" rest of
    Just body -> validNamespace ns && validBody body
    Nothing   -> False
  where
    (ns, rest) = T.breakOn "::" t

    validNamespace n = case T.uncons n of
      Just (c0, cs) ->
        isAsciiLower c0
          && T.all (\c -> isAsciiLower c || isDigit c || c == '_') cs
      Nothing -> False

    validBody b = case T.uncons b of
      Just ('E', ds) -> T.length ds >= 4 && T.all isDigit ds
      _              -> False

-- ---------------------------------------------------------------------------
-- Url
-- ---------------------------------------------------------------------------

-- | A validated absolute URL. Construct via 'mkUrl' (or, internally only,
-- a literal URL in a @deriveDiagnostic@ spec is validated when the splice runs).
newtype Url = Url Text
  deriving (Eq, Ord, Show)

-- | The URL as text.
unUrl :: Url -> Text
unUrl (Url t) = t

-- | Why 'mkUrl' rejected an input.
data UrlError
  = EmptyUrl
  | NotAbsoluteUri Text
  | DisallowedScheme Text
    -- ^ 'mkWebUrl' only: the URI is absolute but its scheme is not @http@ or
    -- @https@; carries the scheme.
  deriving (Eq, Show)

-- | Build a 'Url', requiring it to parse as an absolute URI.
mkUrl :: Text -> Either UrlError Url
mkUrl t
  | T.null t                            = Left EmptyUrl
  | isJust (parseAbsoluteURI (T.unpack t)) = Right (Url t)
  | otherwise                           = Left (NotAbsoluteUri t)

-- | 'mkUrl', and additionally require an @http@ or @https@ scheme. Use it for
-- a URL taken from data you do not control: 'mkUrl' accepts any absolute URI,
-- including @javascript:@, @file:@ and custom handler schemes, which a terminal
-- that follows hyperlinks may act on. The graphical renderer only makes a
-- clickable link of a web URL, whichever constructor built it.
mkWebUrl :: Text -> Either UrlError Url
mkWebUrl t = do
  u <- mkUrl t
  if isWebUrl u then Right u else Left (DisallowedScheme (urlScheme u))

-- | The scheme of a URL, lower-cased, without the colon.
urlScheme :: Url -> Text
urlScheme (Url t) = T.toLower (T.takeWhile (/= ':') t)

-- | Whether a URL has an @http@ or @https@ scheme.
isWebUrl :: Url -> Bool
isWebUrl u = urlScheme u `elem` ["http", "https"]


-- ---------------------------------------------------------------------------
-- Severity
-- ---------------------------------------------------------------------------

-- | Diagnostic severity. Ordered 'SevAdvice' < 'SevWarning' < 'SevError'.
data Severity
  = SevAdvice
  | SevWarning
  | SevError
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The display strings for a severity, kept in one place so the graphical
-- and narratable handlers read from a single source of
-- truth rather than scattered literals. The JSON handler uses
-- 'severityJsonTag' instead.
data SeverityLabels = SeverityLabels
  { severityGraphicalHeader  :: !Text  -- ^ e.g. @"error:"@
  , severityNarratablePrefix :: !Text  -- ^ e.g. @"Error,"@
  }
  deriving (Eq, Show)

-- | The single mapping from 'Severity' to its human-facing display strings.
severityLabels :: Severity -> SeverityLabels
severityLabels = \case
  SevAdvice  -> SeverityLabels "advice:"  "Advice,"
  SevWarning -> SeverityLabels "warning:" "Warning,"
  SevError   -> SeverityLabels "error:"   "Error,"

-- | The bare lowercase JSON tag for a 'Severity'.
severityJsonTag :: Severity -> Text
severityJsonTag = \case
  SevAdvice  -> "advice"
  SevWarning -> "warning"
  SevError   -> "error"

-- ---------------------------------------------------------------------------
-- DiagnosticId
-- ---------------------------------------------------------------------------

-- | An opaque identity key used only to detect cycles in @related@ chains
-- . Any 'Text' is a valid id, so 'mkDiagnosticId' is total; the
-- constructor stays hidden so an invariant could be added later without an API
-- break.
newtype DiagnosticId = DiagnosticId Text
  deriving (Eq, Ord, Show)

-- | The identity as text.
unDiagnosticId :: DiagnosticId -> Text
unDiagnosticId (DiagnosticId t) = t

-- | Build a 'DiagnosticId'. Total: any 'Text' is a valid comparison key.
mkDiagnosticId :: Text -> DiagnosticId
mkDiagnosticId = DiagnosticId

-- ---------------------------------------------------------------------------
-- NFData
-- ---------------------------------------------------------------------------
--
-- So a diagnostic can be forced, stored in a strict structure or sent between
-- threads without a leak: every value type here can be evaluated to normal form.

instance NFData Offset         where rnf (Offset n) = rnf n
instance NFData Length         where rnf (Length n) = rnf n
instance NFData LineCol        where rnf (LineCol l c) = rnf l `seq` rnf c
instance NFData DiagnosticCode where rnf (DiagnosticCode t) = rnf t
instance NFData Url            where rnf (Url t) = rnf t
instance NFData DiagnosticId   where rnf (DiagnosticId t) = rnf t
instance NFData Severity       where rnf s = s `seq` ()

-- | The line index is a cache derived from the text, so only the name and the
-- text are forced.
instance NFData NamedSource where
  rnf ns = rnf (sourceName ns) `seq` rnf (sourceText ns)

-- ---------------------------------------------------------------------------
-- Lift
-- ---------------------------------------------------------------------------
--
-- A @deriveDiagnostic@ splice validates a code or a URL when it runs and then
-- lifts the validated value, so no unchecked constructor has to be exported.
-- The instances are written out, not derived: the derived instance for 'Text'
-- produces a low-level literal whose shape depends on the @text@ version, and
-- the generated code should read the same on every supported compiler.

instance Lift DiagnosticCode where
  lift (DiagnosticCode t) =
    [| DiagnosticCode (T.pack $(pure (TH.LitE (TH.StringL (T.unpack t))))) |]
  liftTyped = unsafeCodeCoerce . lift

instance Lift Url where
  lift (Url t) = [| Url (T.pack $(pure (TH.LitE (TH.StringL (T.unpack t))))) |]
  liftTyped = unsafeCodeCoerce . lift
