{-# LANGUAGE OverloadedStrings #-}

-- | Settings and URLs that cannot be set to something unsafe: the setters clamp,
-- and only web URLs become clickable links.
module SafeDefaults (group) where

import           Data.Text              (Text)
import           Numeric.Natural        (Natural)
import qualified Data.Text              as T
import           Prettyprinter          (pretty)

import           Hedgehog
import qualified Hedgehog.Gen           as Gen
import qualified Hedgehog.Range         as Range

import           RenderUtil             (plainConfig, renderG)
import           Tadka
import           Tadka.Internal.Config  (configContextLines, configTabWidth)
import           Tadka.Internal.Types   (isWebUrl)

group :: Group
group = Group "safe defaults"
  [ ("a tab width is always in 1..16",                              prop_tabWidthTotal)
  , ("withContextLines takes a count that cannot be negative",      prop_contextCount)
  , ("mkWebUrl accepts only http and https",                     prop_webUrl)
  , ("a non-web URL is shown as text, never as an OSC 8 link",   prop_noLinkForOtherSchemes)
  ]

-- | A tab width exists only in 1 to 16: 'mkTabWidth' refuses the rest, and
-- 'clampTabWidth' moves any value into range.
prop_tabWidthTotal :: Property
prop_tabWidthTotal = withTests 300 . property $ do
  n <- forAll (Gen.int (Range.linearFrom 0 (-1000) 1000))
  case mkTabWidth n of
    Just w  -> do assert (n >= 1 && n <= 16); unTabWidth w === n
    Nothing -> assert (n < 1 || n > 16)
  let c = unTabWidth (clampTabWidth n)
  assert (c >= 1 && c <= 16)
  if n >= 1 && n <= 16 then c === n else success
  -- what a Config stores is always valid
  let stored = unTabWidth (configTabWidth (withTabWidth (clampTabWidth n) defaultConfig))
  assert (stored >= 1 && stored <= 16)

prop_contextCount :: Property
prop_contextCount = withTests 100 . property $ do
  n <- forAll (Gen.integral (Range.linear 0 1000)) :: PropertyT IO Natural
  configContextLines (withContextLines n defaultConfig) === Just n

prop_webUrl :: Property
prop_webUrl = withTests 1 . property $ do
  assert (either (const False) isWebUrl (mkWebUrl "https://example.com/x"))
  assert (either (const False) isWebUrl (mkWebUrl "HTTP://example.com/"))
  mkWebUrl "javascript:alert(1)" === Left (DisallowedScheme "javascript")
  mkWebUrl "file:///etc/passwd"  === Left (DisallowedScheme "file")
  mkWebUrl "ssh://host/x"        === Left (DisallowedScheme "ssh")
  mkWebUrl ""                    === Left EmptyUrl
  mkWebUrl "not a url"           === Left (NotAbsoluteUri "not a url")

newtype Linked = Linked Url

instance Diagnostic Linked where
  message _  = pretty ("see the docs" :: Text)
  url (Linked u) = Just u

prop_noLinkForOtherSchemes :: Property
prop_noLinkForOtherSchemes = withTests 1 . property $ do
  let cfg    = withHyperlinkMode HyperlinkAlways plainConfig
      mk t   = Linked (either (error . show) id (mkUrl t))
      web    = renderG cfg (mk "https://example.com/")
      other  = renderG cfg (mk "file:///etc/passwd")
  assert ("\ESC]8;;" `T.isInfixOf` web)
  assert (not ("\ESC]8;;" `T.isInfixOf` other))
  assert ("file:///etc/passwd" `T.isInfixOf` other)   -- still visible as text
