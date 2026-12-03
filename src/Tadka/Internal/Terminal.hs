-- | Terminal-capability detection and the pure resolution of @Auto@ render
-- modes into concrete ones (post-v1 hardening). Detection (the only IO here)
-- gathers capabilities; 'resolveConfig' — pure and total — turns 'ColorAuto',
-- 'UnicodeAuto', and 'HyperlinkAuto' into concrete modes, so
-- 'Tadka.Internal.Render.selectRenderer' stays pure. Explicit modes are always
-- passed through unchanged.
--
-- No compatibility guarantee.
module Tadka.Internal.Terminal
  ( TerminalCaps (..)
  , noCaps
  , capsFromEnv
  , detectTerminalCaps
  , handleIsUnicode
  , handleCanEncode
  , resolveColor
  , resolveUnicode
  , resolveHyperlink
  , resolveConfig
  , ResolvedConfig
  , resolvedConfig
  , pureConfig
  , resolveConfigWith
  , resolveConfigFor
  , resolvedColor
  , resolvedUnicode
  , resolvedHyperlinks
  ) where

import           Data.Maybe          (catMaybes, listToMaybe)
import qualified Data.Text           as T
import           System.Environment  (lookupEnv)
import           Data.Char           (toUpper)
import           System.Console.ANSI (hSupportsANSI)
import           GHC.IO.Encoding     (TextEncoding (textEncodingName))
import           System.IO           (Handle, hGetEncoding)

import           Tadka.Internal.Config (ColorMode (..), Config, HyperlinkMode (..),
                                        UnicodeMode (..), configColorMode,
                                        configHyperlinkMode, configUnicodeMode,
                                        withColorMode, withHyperlinkMode,
                                        withUnicodeMode)

-- | Detected capabilities of an output destination and environment.
data TerminalCaps = TerminalCaps
  { capIsTerminal      :: Bool   -- ^ the handle is a terminal that understands ANSI escapes (not @TERM=dumb@)
  , capNoColor         :: Bool   -- ^ @NO_COLOR@ is set to a non-empty value
  , capForceColor      :: Bool   -- ^ @CLICOLOR_FORCE@ or @FORCE_COLOR@ is set to a value other than empty, @0@ or @false@
  , capUnicode         :: Bool   -- ^ the locale looks UTF-8 and the handle's own encoding is a Unicode one
  , capNoHyperlink     :: Bool   -- ^ @NO_HYPERLINK@ is set to a non-empty value
  , capForceHyperlink  :: Bool   -- ^ @FORCE_HYPERLINK@ is set to a value other than empty or @0@
  , capCliColorOff     :: Bool   -- ^ @CLICOLOR=0@: colour off unless forced
  }
  deriving (Eq, Show)

-- | The capabilities of a destination about which nothing is known: not a
-- terminal, no environment variables, not Unicode. Resolving a 'Config'
-- against this gives the deterministic, plain rendering that the pure
-- 'Tadka.Internal.Render.selectRenderer' uses for any mode still @Auto@.
noCaps :: TerminalCaps
noCaps = TerminalCaps
  { capIsTerminal = False, capNoColor = False, capForceColor = False
  , capUnicode = False, capNoHyperlink = False, capForceHyperlink = False
  , capCliColorOff = False }

-- | The environment variables 'capsFromEnv' reads.
envNames :: [String]
envNames =
  [ "NO_COLOR", "CLICOLOR", "CLICOLOR_FORCE", "FORCE_COLOR"
  , "NO_HYPERLINK", "FORCE_HYPERLINK" ]

-- | Interpret the colour and hyperlink environment variables, given a lookup
-- function, whether the destination is an ANSI terminal, and whether it can
-- show Unicode. Pure, so the conventions can be tested without touching the
-- process environment.
--
-- * @NO_COLOR@ (<https://no-color.org>) applies only when set /and non-empty/.
-- * @CLICOLOR_FORCE@ and @FORCE_COLOR@ force colour on, except when empty,
--   @0@ or (for @FORCE_COLOR@) @false@.
-- * @CLICOLOR=0@ turns colour off when nothing forces it on.
-- * @NO_HYPERLINK@ and @FORCE_HYPERLINK@ follow the same shapes.
capsFromEnv :: (String -> Maybe String) -> Bool -> Bool -> TerminalCaps
capsFromEnv env isTerm uni = TerminalCaps
  { capIsTerminal     = isTerm
  , capNoColor        = nonEmpty "NO_COLOR"
  , capForceColor     = truthy "CLICOLOR_FORCE" || truthy "FORCE_COLOR"
  , capUnicode        = uni
  , capNoHyperlink    = nonEmpty "NO_HYPERLINK"
  , capForceHyperlink = truthy "FORCE_HYPERLINK"
  , capCliColorOff    = env "CLICOLOR" == Just "0"
  }
  where
    nonEmpty k = maybe False (not . null) (env k)
    truthy k   = maybe False (`notElem` ["", "0", "false"]) (env k)

-- | Gather capabilities for a handle: whether it is an ANSI terminal (via
-- 'System.Console.ANSI.hSupportsANSI', which also answers correctly for
-- Windows consoles and @TERM=dumb@), the colour and hyperlink environment
-- variables ('capsFromEnv'), and a UTF-8 locale check (@LC_ALL@ >
-- @LC_CTYPE@ > @LANG@, POSIX precedence).
--
-- @FORCE_HYPERLINK@ is the convention the @supports-hyperlinks@ package (used
-- by Yarn and other JS CLIs) already established for forcing OSC 8 on.
-- @NO_HYPERLINK@ has no equivalent cross-tool precedent the way @NO_COLOR@
-- does; it is a tadka-local variable that mirrors @NO_COLOR@'s shape.
detectTerminalCaps :: Handle -> IO TerminalCaps
detectTerminalCaps h = do
  term       <- hSupportsANSI h
  vals       <- catMaybes <$> traverse (\k -> fmap (k,) <$> lookupEnv k) envNames
  localeUtf8 <- localeIsUtf8
  handleUtf8 <- handleIsUnicode h
  pure (capsFromEnv (`lookup` vals) term (localeUtf8 && handleUtf8))

-- | Whether the handle's own text encoding is a Unicode one (UTF-8, UTF-16,
-- UTF-32). The locale environment variables say what the terminal probably
-- supports, but the encoding actually installed on the 'Handle' decides
-- whether writing a non-ASCII character succeeds, and the two can differ
-- (a C locale, an @hSetEncoding@ call, a binary-mode handle, which has no
-- text encoding at all and is treated as not Unicode).
handleIsUnicode :: Handle -> IO Bool
handleIsUnicode h = do
  menc <- hGetEncoding h
  pure $ case menc of
    Nothing  -> False
    Just enc -> take 3 (encodingName enc) == "UTF"

-- | The upper-cased name of a text encoding, from the documented
-- 'textEncodingName' field (exported by @GHC.IO.Encoding@; @System.IO@ keeps
-- 'TextEncoding' abstract), without a @\/\/TRANSLIT@ or @\/\/IGNORE@ suffix.
encodingName :: TextEncoding -> String
encodingName = map toUpper . takeWhile (/= '/') . textEncodingName

-- | Which characters the handle's encoding can write, for a handle that is not
-- Unicode. Every handle can write ASCII; an ISO-8859-1 (Latin-1) handle can
-- also write U+0080 to U+00FF. Anything else is reported as not writable, so
-- the caller replaces it. A binary handle (no text encoding) writes nothing
-- beyond ASCII.
handleCanEncode :: Handle -> IO (Char -> Bool)
handleCanEncode h = do
  menc <- hGetEncoding h
  pure $ case menc of
    Just enc | encodingName enc `elem` ["ISO-8859-1", "ISO8859-1", "LATIN1"] -> (<= '\xFF')
    _                                                                        -> (< '\x80')

localeIsUtf8 :: IO Bool
localeIsUtf8 = do
  vals <- traverse lookupEnv ["LC_ALL", "LC_CTYPE", "LANG"]
  let active = listToMaybe [ v | Just v <- vals, not (null v) ]
  pure (maybe False (T.isInfixOf (T.pack "utf") . T.toLower . T.pack) active)

-- | Resolve a colour mode against capabilities. Explicit modes pass through;
-- @Auto@ obeys @NO_COLOR@ (off), then @CLICOLOR_FORCE@\/@FORCE_COLOR@ (on), then
-- @CLICOLOR=0@ (off), then whether the destination is an ANSI terminal.
resolveColor :: TerminalCaps -> ColorMode -> ColorMode
resolveColor _    ColorAlways = ColorAlways
resolveColor _    ColorNever  = ColorNever
resolveColor caps ColorAuto
  | capNoColor caps      = ColorNever
  | capForceColor caps   = ColorAlways
  | capCliColorOff caps  = ColorNever
  | capIsTerminal caps   = ColorAlways
  | otherwise            = ColorNever

-- | Resolve a Unicode mode against capabilities. Explicit modes pass through;
-- @Auto@ becomes 'UnicodeAlways' on a UTF-8 locale, else 'UnicodeAscii'.
resolveUnicode :: TerminalCaps -> UnicodeMode -> UnicodeMode
resolveUnicode _    UnicodeAlways = UnicodeAlways
resolveUnicode _    UnicodeAscii  = UnicodeAscii
resolveUnicode caps UnicodeAuto
  | capUnicode caps = UnicodeAlways
  | otherwise       = UnicodeAscii

-- | Resolve a hyperlink mode against capabilities. Explicit modes pass
-- through; @Auto@ obeys @NO_HYPERLINK@ (off), then @FORCE_HYPERLINK@ (on),
-- then TTY status — the same three-tier shape as 'resolveColor', since both
-- ultimately answer "can this destination usefully show a terminal escape?".
resolveHyperlink :: TerminalCaps -> HyperlinkMode -> HyperlinkMode
resolveHyperlink _    HyperlinkAlways = HyperlinkAlways
resolveHyperlink _    HyperlinkNever  = HyperlinkNever
resolveHyperlink caps HyperlinkAuto
  | capNoHyperlink caps    = HyperlinkNever
  | capForceHyperlink caps = HyperlinkAlways
  | capIsTerminal caps     = HyperlinkAlways
  | otherwise              = HyperlinkNever

-- | Resolve all three @Auto@ modes in a 'Config' to concrete modes.
resolveConfig :: TerminalCaps -> Config -> Config
resolveConfig caps cfg =
    withUnicodeMode   (resolveUnicode   caps (configUnicodeMode   cfg))
  . withColorMode     (resolveColor     caps (configColorMode     cfg))
  . withHyperlinkMode (resolveHyperlink caps (configHyperlinkMode cfg))
  $ cfg

-- ---------------------------------------------------------------------------
-- ResolvedConfig
-- ---------------------------------------------------------------------------

-- | A 'Config' whose colour, Unicode and hyperlink modes have all been decided:
-- none is @Auto@. It can only be built by resolving a 'Config' against a
-- destination ('resolveConfigFor'), against known capabilities
-- ('resolveConfigWith'), or against none ('pureConfig'), so a renderer, which
-- takes one, is never handed an undecided mode and never has to guess.
newtype ResolvedConfig = ResolvedConfig Config
  deriving (Eq, Show)

-- | The settings behind a 'ResolvedConfig'. Its three modes are never @Auto@.
resolvedConfig :: ResolvedConfig -> Config
resolvedConfig (ResolvedConfig c) = c

-- | Resolve a 'Config' without looking at any terminal: every @Auto@ mode
-- becomes off (no colour, ASCII glyphs, no links), and an explicit @Always@ is
-- kept. Deterministic, so the output is the same wherever it runs; use it for
-- logs, tests and anything that is not a terminal.
pureConfig :: Config -> ResolvedConfig
pureConfig = resolveConfigWith noCaps

-- | Resolve a 'Config' against given capabilities.
resolveConfigWith :: TerminalCaps -> Config -> ResolvedConfig
resolveConfigWith caps = ResolvedConfig . resolveConfig caps

-- | Resolve a 'Config' against the handle that the report will be written to:
-- terminal detection, the colour and hyperlink environment variables, and the
-- handle's own encoding. This is what makes @Auto@ mean something.
resolveConfigFor :: Handle -> Config -> IO ResolvedConfig
resolveConfigFor h cfg = (`resolveConfigWith` cfg) <$> detectTerminalCaps h

-- | Whether the resolved configuration colours output.
resolvedColor :: ResolvedConfig -> Bool
resolvedColor (ResolvedConfig c) = configColorMode c == ColorAlways

-- | Whether the resolved configuration uses Unicode glyphs.
resolvedUnicode :: ResolvedConfig -> Bool
resolvedUnicode (ResolvedConfig c) = configUnicodeMode c /= UnicodeAscii

-- | Whether the resolved configuration makes web URLs into clickable links.
resolvedHyperlinks :: ResolvedConfig -> Bool
resolvedHyperlinks (ResolvedConfig c) = configHyperlinkMode c == HyperlinkAlways
