{-# LANGUAGE OverloadedStrings #-}

-- | Settings and URLs that cannot be set to something unsafe: the setters clamp,
-- and only web URLs become clickable links.
module SafeDefaults (group) where

import           Data.Text              (Text)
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
  [ ("withTabWidth clamps to 1..16 when it is set",              prop_tabClamp)
  , ("withContextLines never stores a negative count",           prop_contextClamp)
  , ("mkWebUrl accepts only http and https",                     prop_webUrl)
  , ("a non-web URL is shown as text, never as an OSC 8 link",   prop_noLinkForOtherSchemes)
  ]

prop_tabClamp :: Property
prop_tabClamp = withTests 200 . property $ do
  n <- forAll (Gen.int (Range.linearFrom 0 (-1000) 1000))
  let w = configTabWidth (withTabWidth n defaultConfig)
  assert (w >= 1 && w <= 16)
  if n >= 1 && n <= 16 then w === n else success

prop_contextClamp :: Property
prop_contextClamp = withTests 200 . property $ do
  n <- forAll (Gen.int (Range.linearFrom 0 (-1000) 1000))
  configContextLines (withContextLines n defaultConfig) === Just (max 0 n)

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
