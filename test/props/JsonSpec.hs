{-# LANGUAGE GADTs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Properties: the @stale@ flag is derived from 'LabelState' (not
-- inferred from absence), and a totality smoke check for the JSON handler.
module JsonSpec (group) where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson qualified as A
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import GenDiag (GD (..), genGD, selfJust, selfNothing)
import Hedgehog
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Prettyprinter (pretty)
import Tadka
import Tadka.Internal (buildContext)
import Tadka.Internal.Related (walkRelated)
import Tadka.Internal.Renderer.Json (DiagnosticDTO, LabelDTO (..), dtoLabels, toDTO)

group :: Group
group =
  Group
    "JSON handler + DTO"
    [ ("ok label -> stale:false with position", prop_okLabel),
      ("stale label -> stale:true, null position", prop_staleLabel),
      ("JSON render is total (fuelled)", prop_totality),
      ("JSON render is total (pathological)", prop_totalityCycles),
      ("a DTO reads back as the DTO it was written from", prop_dtoReadsBack),
      ("the rendered JSON reads back, schemaVersion included", prop_rootReadsBack)
    ]

rightOrErr :: (Show a) => Either a b -> b
rightOrErr = either (error . show) id

-- Build a one-label DTO for a diagnostic with the given span over "abcdef".
labelOf :: Int -> Int -> LabelDTO
labelOf off len =
  case dtoLabels
    (toDTO CauseSummary 8 (walkRelated 8 (SomeDiagnostic d))) of
    (l : _) -> l
    [] -> error "labelOf: expected exactly one label"
  where
    src = rightOrErr (mkNamedSource "f.hs" "abcdef")
    d =
      GD
        "m"
        Nothing
        (buildContext src [(rightOrErr (mkSpan off len), Just (pretty ("x" :: Text)))])
        Nothing
        Nothing
        []
        Nothing
        Nothing

prop_okLabel :: Property
prop_okLabel = property $ do
  len <- forAll (Gen.int (Range.linear 1 3))
  let l = labelOf 1 len -- in bounds => LabelOk
  ldStale l === False
  ldLine l === Just 1
  ldLength l === Just len

prop_staleLabel :: Property
prop_staleLabel = withTests 1 . property $ do
  let l = labelOf 100 3 -- out of bounds => LabelStale
  ldStale l === True
  ldLine l === Nothing
  ldColumn l === Nothing
  ldLength l === Nothing

renderJsonText :: (Diagnostic e) => e -> Text
renderJsonText e = case selectRenderer . pureConfig $ (withTarget TJson defaultConfig) of
  SomeRenderer r@(Json _) -> TL.toStrict (TLE.decodeUtf8 (A.encode (render r e)))
  _ -> ""

prop_totality :: Property
prop_totality = property $ do
  fuel <- forAll (Gen.int (Range.linear 0 3))
  d <- forAllWith (const "<generated diagnostic>") (genGD fuel)
  res <- liftIO (try (evaluate (T.length (renderJsonText d))) :: IO (Either SomeException Int))
  case res of
    Right _ -> success
    Left e -> annotate (show e) >> failure

prop_totalityCycles :: Property
prop_totalityCycles = withTests 1 . property $ do
  res <-
    liftIO
      ( try (evaluate (sum (map (T.length . renderJsonText) [selfNothing, selfJust]))) ::
          IO (Either SomeException Int)
      )
  case res of
    Right _ -> success
    Left e -> annotate (show e) >> failure

-- | Whatever the JSON writer produces, the reader accepts and reconstructs, for
-- both cause shapes. A consumer written in Haskell relies on this.
prop_dtoReadsBack :: Property
prop_dtoReadsBack = property $ do
  fuel <- forAll (Gen.int (Range.linear 0 3))
  d <- forAllWith (const "<generated diagnostic>") (genGD fuel)
  cd <- forAll (Gen.element [CauseSummary, CauseFull])
  let dto = toDTO cd 8 (walkRelated 8 (SomeDiagnostic d))
  A.fromJSON (A.toJSON dto) === A.Success dto

-- | The root object of a real report carries an extra @schemaVersion@ key; the
-- reader ignores it.
prop_rootReadsBack :: Property
prop_rootReadsBack = property $ do
  fuel <- forAll (Gen.int (Range.linear 0 3))
  d <- forAllWith (const "<generated diagnostic>") (genGD fuel)
  case selectRenderer . pureConfig $ withTarget TJson defaultConfig of
    SomeRenderer r@(Json _) -> case A.fromJSON (render r d) :: A.Result DiagnosticDTO of
      A.Success _ -> success
      A.Error msg -> annotate msg >> failure
    _ -> failure
