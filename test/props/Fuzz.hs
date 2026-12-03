{-# LANGUAGE OverloadedStrings #-}

-- | Totality under hostile input: whatever text, spans and settings arrive, every
-- renderer returns (never throws, never loops) and the JSON renderer's output
-- stays valid JSON.
module Fuzz (group) where

import qualified Data.Aeson             as A
import qualified Data.ByteString.Lazy   as BL
import           Data.List.NonEmpty     (NonEmpty (..))
import           Data.Text              (Text)
import qualified Data.Text              as T
import qualified Data.Text.Encoding     as TE
import           Prettyprinter          (pretty)

import           Hedgehog
import qualified Hedgehog.Gen           as Gen
import qualified Hedgehog.Range         as Range

import           RenderUtil             (plainConfig, renderG, renderJ, renderN)
import           Tadka

group :: Group
group = Group "fuzz: totality on hostile input"
  [ ("every renderer is total over arbitrary text, spans and settings", prop_total)
  , ("the JSON renderer always emits valid JSON",                       prop_validJson)
  ]

data Fuzzed = Fuzzed Text NamedSource [(Int, Int, Maybe Text)]

instance Diagnostic Fuzzed where
  message (Fuzzed m _ _) = pretty m
  help    (Fuzzed _ _ _) = Just (pretty ("try again\nlater" :: Text))
  context (Fuzzed _ src ls) = case [ Labeled sp k (pretty <$> t)
                                   | (j, (o, n, t)) <- zip [0 :: Int ..] ls
                                   , Right sp <- [mkSpan o n]
                                   , let k = if j == 0 then Primary else Secondary ] of
    []       -> NoContext
    (l : rs) -> mkContextDegrading src (l :| rs)

genText :: Range Int -> Gen Text
genText r = Gen.text r (Gen.frequency
  [ (3, Gen.alphaNum), (1, Gen.element ("\n\t\r \ESC\x9b\x202E\x2028\xFFFD" :: String))
  , (1, Gen.unicode), (1, Gen.element ("漢字🙂é\x0301" :: String)) ])

genFuzzed :: Gen Fuzzed
genFuzzed = do
  msg <- genText (Range.linear 0 20)
  txt <- genText (Range.linear 1 120)
  ls  <- Gen.list (Range.linear 0 6) ((,,) <$> Gen.int (Range.linear 0 150)
                                           <*> Gen.int (Range.linear 0 40)
                                           <*> Gen.maybe (genText (Range.linear 0 12)))
  pure (Fuzzed msg (either (error . show) id (mkNamedSource "fuzz.hs" txt)) ls)

genConfig :: Gen Config
genConfig = do
  tw <- Gen.int (Range.linear 1 9)
  cl <- Gen.maybe (Gen.int (Range.linear 0 4))
  u  <- Gen.element [UnicodeAlways, UnicodeAscii]
  c  <- Gen.element [ColorAlways, ColorNever]
  pure (maybe id (withContextLines . fromIntegral) cl
          (withTabWidth (clampTabWidth tw) (withUnicodeMode u (withColorMode c plainConfig))))

showFuzzed :: Fuzzed -> String
showFuzzed (Fuzzed m s ls) = show (m, s, ls)

prop_total :: Property
prop_total = withTests 500 . property $ do
  d   <- forAllWith showFuzzed genFuzzed
  cfg <- forAllWith (const "<config>") genConfig
  assert (T.length (renderG cfg d) >= 0)
  assert (T.length (renderN cfg d) >= 0)
  assert (T.length (renderJ cfg d) > 0)

prop_validJson :: Property
prop_validJson = withTests 300 . property $ do
  d <- forAllWith showFuzzed genFuzzed
  let out = renderJ plainConfig d
  case A.decode (BL.fromStrict (TE.encodeUtf8 out)) :: Maybe A.Value of
    Just _  -> success
    Nothing -> annotate (T.unpack out) >> failure
