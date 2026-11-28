{-# LANGUAGE OverloadedStrings #-}

-- | Regenerates @src/Tadka/Internal/Width/Table.hs@ from a pinned snapshot of
-- the Unicode Character Database (East-Asian-width, general categories for
-- zero-width marks, and grapheme-cluster-break properties).
--
-- This is developer tooling, not part of the published package. It uses only
-- GHC boot libraries so it runs under @runghc tools/gen-width-table.hs@ with no
-- cabal environment. Missing UCD source files are fetched with @curl@ into
-- @tools/.ucd-cache/@ (gitignored); the checked-in artifact is @Table.hs@.
--
-- The UCD version is pinned in 'ucdVersion' and echoed into the generated
-- file's header (UCD version drift).
--
-- Usage:
--
-- > runghc tools/gen-width-table.hs            -- regenerate Table.hs
-- > runghc tools/gen-width-table.hs --check    -- fail if Table.hs differs from a regeneration
-- > runghc tools/gen-width-table.hs --record   -- (re)write tools/ucd-checksums.txt
--
-- Integrity: every downloaded file is checked against the SHA-256 recorded in
-- @tools/ucd-checksums.txt@ (committed). A mismatch is an error: the file the
-- generator would consume is not the file that was reviewed. A file with no
-- recorded digest is accepted with a warning; run @--record@ once after
-- bumping 'ucdVersion', review the diff, and commit the digests.
--
-- To move to a newer Unicode version: change 'ucdVersion', delete
-- @tools/.ucd-cache/@ and @tools/ucd-checksums.txt@, run with @--record@, then
-- run the generator and review the diff of @Table.hs@.
module Main (main) where

import           Control.Exception (IOException, try)
import           Control.Monad     (forM, unless, when)
import           GHC.IO.Encoding   (setLocaleEncoding, utf8)
import           Data.List         (sort)
import           Data.Text         (Text)
import qualified Data.Text         as T
import qualified Data.Text.IO      as TIO
import           Numeric           (readHex)
import           System.Directory  (createDirectoryIfMissing, doesFileExist)
import           System.Environment (getArgs)
import           System.Exit       (die)
import           System.FilePath   ((</>))
import           System.Process    (callProcess, readProcess)

-- | Pinned Unicode Character Database version. Bump deliberately and rerun.
ucdVersion :: String
ucdVersion = "15.1.0"

ucdBaseUrl :: String
ucdBaseUrl = "https://www.unicode.org/Public/" <> ucdVersion <> "/ucd"

cacheDir :: FilePath
cacheDir = "tools" </> ".ucd-cache"

outFile :: FilePath
outFile = "src" </> "Tadka" </> "Internal" </> "Width" </> "Table.hs"

-- | (relative-url-path, cached-basename) for each source file we consume.
sources :: [(String, FilePath)]
sources =
  [ ("EastAsianWidth.txt",                     "EastAsianWidth.txt")
  , ("extracted/DerivedGeneralCategory.txt",   "DerivedGeneralCategory.txt")
  , ("auxiliary/GraphemeBreakProperty.txt",    "GraphemeBreakProperty.txt")
  , ("emoji/emoji-data.txt",                   "emoji-data.txt")
  ]

checksumFile :: FilePath
checksumFile = "tools" </> "ucd-checksums.txt"

main :: IO ()
main = do
  setLocaleEncoding utf8  -- UCD files are UTF-8; ambient locale may be POSIX
  args <- getArgs
  let recordMode = "--record" `elem` args
      checkMode  = "--check"  `elem` args
  putStrLn ("tadka width-table generator - UCD " <> ucdVersion)
  createDirectoryIfMissing True cacheDir
  mapM_ ensureCached sources
  digests <- forM sources $ \(_, name) -> do
    d <- sha256 (cacheDir </> name)
    pure (ucdVersion <> "/" <> name, d)
  if recordMode
    then do
      writeFile checksumFile (unlines [ d <> "  " <> k | (k, d) <- digests ])
      putStrLn ("wrote " <> checksumFile)
    else verifyDigests digests

  eaw <- readUcd "EastAsianWidth.txt"
  gc  <- readUcd "DerivedGeneralCategory.txt"
  gbp <- readUcd "GraphemeBreakProperty.txt"
  emo <- readUcd "emoji-data.txt"

  let wide      = coalesce [ r | (r, p) <- eaw, p == "W" || p == "F" ]
      zeroWidth = coalesce [ r | (r, p) <- gc,  p `elem` ["Mn", "Me", "Cf"] ]
      gbFor nm  = coalesce [ r | (r, p) <- gbp, p == nm ]
      extPict   = coalesce [ r | (r, p) <- emo, p == "Extended_Pictographic" ]

  -- Sanity: a truncated or wrongly parsed file must not produce a table that
  -- quietly treats every character as narrow.
  when (length wide < 100 || length zeroWidth < 100 || null extPict) $
    die "parsed UCD data is implausibly small; refusing to write a table"

  let new = renderModule wide zeroWidth gbFor extPict
  if checkMode
    then do
      old <- readFile outFile
      -- Force the read before comparing so the handle is closed.
      if length old `seq` old == new
        then putStrLn (outFile <> " is up to date")
        else die (outFile <> " differs from a regeneration; run the generator and commit the result")
    else do
      writeFile outFile new
      putStrLn ("wrote " <> outFile
                <> " (wide=" <> show (length wide)
                <> ", zero=" <> show (length zeroWidth) <> " ranges)")

-- | SHA-256 of a file, via @sha256sum@ or, where that is missing, @shasum -a 256@.
sha256 :: FilePath -> IO String
sha256 path = do
  r <- try (readProcess "sha256sum" [path] "") :: IO (Either IOException String)
  out <- case r of
    Right o -> pure o
    Left _  -> readProcess "shasum" ["-a", "256", path] ""
  pure (takeWhile (/= ' ') out)

-- | Compare downloaded files with the committed digests. A mismatch is fatal;
-- a file with no recorded digest only warns.
verifyDigests :: [(String, String)] -> IO ()
verifyDigests digests = do
  haveFile <- doesFileExist checksumFile
  recorded <- if haveFile
    then do
      t <- readFile checksumFile
      pure [ (k, d) | l <- lines t, [d, k] <- [words l] ]
    else pure []
  mapM_ (\(k, d) -> case lookup k recorded of
            Nothing -> putStrLn ("warning: no recorded SHA-256 for " <> k
                                 <> " (run with --record, review, commit " <> checksumFile <> ")")
            Just want
              | want == d -> pure ()
              | otherwise -> die ("SHA-256 mismatch for " <> k <> "\n  recorded: " <> want
                                  <> "\n  actual:   " <> d))
        digests

-- | Download a source file into the cache if it is not already present.
ensureCached :: (String, FilePath) -> IO ()
ensureCached (urlPath, name) = do
  let dest = cacheDir </> name
  present <- doesFileExist dest
  unless present $ do
    putStrLn ("fetching " <> urlPath)
    callProcess "curl" ["-sSL", "--max-time", "60", "-o", dest, ucdBaseUrl <> "/" <> urlPath]

-- | Read and parse a cached UCD file, or a descriptive failure. No partial
-- function fires while parsing; a malformed line is reported by value and
-- only turned into a process exit at the IO boundary in 'main'.
readUcd :: FilePath -> IO [((Int, Int), Text)]
readUcd name = do
  contents <- TIO.readFile (cacheDir </> name)
  case concat <$> traverse parseLine (T.lines contents) of
    Right ranges -> pure ranges
    Left err     -> die ("gen-width-table: " <> name <> ": " <> err)

-- | Parse one UCD data line into a code-point range and its property value.
-- Comments (@#@ onward) and blank lines yield no result. Total: failure is
-- reported via 'Left', never a crash.
parseLine :: Text -> Either String [((Int, Int), Text)]
parseLine raw =
  case T.strip (T.takeWhile (/= '#') raw) of
    body | T.null body -> Right []
         | otherwise ->
             case map T.strip (T.splitOn ";" body) of
               (codes : prop : _) -> (\r -> [(r, prop)]) <$> parseCodes codes
               _                  -> Right []

parseCodes :: Text -> Either String (Int, Int)
parseCodes t =
  case traverse hex (T.splitOn ".." t) of
    Right [x]    -> Right (x, x)
    Right [a, b] -> Right (a, b)
    Right _      -> Left ("malformed code range: " <> T.unpack t)
    Left err     -> Left err

hex :: Text -> Either String Int
hex t = case readHex (T.unpack t) of
  [(n, "")] -> Right n
  _         -> Left ("bad hex: " <> T.unpack t)

-- | Sort and merge adjacent/overlapping ranges into a minimal ascending list.
coalesce :: [(Int, Int)] -> [(Int, Int)]
coalesce = go . sort
  where
    go []  = []
    go [r] = [r]
    go ((a, b) : (c, d) : rest)
      | c <= b + 1 = go ((a, max b d) : rest)
      | otherwise  = (a, b) : go ((c, d) : rest)

-- | Emit the generated module. Grapheme-break properties are written as one
-- list per property so the generated file has no dependency on the @GBProp@
-- type (which lives in the hand-written 'Tadka.Internal.Width').
renderModule
  :: [(Int, Int)]
  -> [(Int, Int)]
  -> (Text -> [(Int, Int)])
  -> [(Int, Int)]
  -> String
renderModule wide zeroWidth gbFor extPict = unlines $
  [ "-- | GENERATED by tools/gen-width-table.hs - DO NOT EDIT BY HAND."
  , "-- Unicode Character Database version: " <> ucdVersion <> "."
  , "-- Regenerate with: runghc tools/gen-width-table.hs"
  , "--"
  , "-- No compatibility guarantee (internal). Each list is ascending and"
  , "-- coalesced; entries are inclusive @(lo, hi)@ code-point ranges."
  , "module Tadka.Internal.Width.Table"
  , "  ( ucdVersion"
  , "  , wideRanges"
  , "  , zeroWidthRanges"
  , "  , gbCR, gbLF, gbControl, gbExtend, gbZWJ, gbRegionalIndicator"
  , "  , gbPrepend, gbSpacingMark, gbL, gbV, gbT, gbLV, gbLVT"
  , "  , gbExtendedPictographic"
  , "  ) where"
  , ""
  , "-- | The UCD version this table was generated from."
  , "ucdVersion :: String"
  , "ucdVersion = " <> show ucdVersion
  , ""
  ] ++ renderList "wideRanges" wide
    ++ renderList "zeroWidthRanges" zeroWidth
    ++ renderList "gbCR"                 (gbFor "CR")
    ++ renderList "gbLF"                 (gbFor "LF")
    ++ renderList "gbControl"            (gbFor "Control")
    ++ renderList "gbExtend"             (gbFor "Extend")
    ++ renderList "gbZWJ"                (gbFor "ZWJ")
    ++ renderList "gbRegionalIndicator"  (gbFor "Regional_Indicator")
    ++ renderList "gbPrepend"            (gbFor "Prepend")
    ++ renderList "gbSpacingMark"        (gbFor "SpacingMark")
    ++ renderList "gbL"                  (gbFor "L")
    ++ renderList "gbV"                  (gbFor "V")
    ++ renderList "gbT"                  (gbFor "T")
    ++ renderList "gbLV"                 (gbFor "LV")
    ++ renderList "gbLVT"                (gbFor "LVT")
    ++ renderList "gbExtendedPictographic" extPict

renderList :: String -> [(Int, Int)] -> [String]
renderList name ranges =
  [ name <> " :: [(Int, Int)]"
  , name <> " ="
  ] ++ body ++ [""]
  where
    body = case ranges of
      [] -> ["  []"]
      _  -> zipWith prefix ("  [ " : repeat "  , ") ranges ++ ["  ]"]
    prefix p (lo, hi) = p <> "(0x" <> showHexU lo <> ", 0x" <> showHexU hi <> ")"

showHexU :: Int -> String
showHexU n =
  let s = showHexRaw n
  in replicate (max 0 (4 - length s)) '0' ++ s
  where
    showHexRaw x = if x == 0 then "0" else go x ""
    go 0 acc = acc
    go x acc = go (x `div` 16) (digit (x `mod` 16) : acc)
    digit d | d < 10    = toEnum (fromEnum '0' + d)
            | otherwise = toEnum (fromEnum 'A' + d - 10)
