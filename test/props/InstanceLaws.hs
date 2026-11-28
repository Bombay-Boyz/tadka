{-# LANGUAGE OverloadedStrings #-}

-- | 'SomeDiagnostic' and 'DiagnosticException' are themselves diagnostics, and
-- must be indistinguishable from the value they wrap: rendering the wrapper is
-- rendering the value, in every renderer.
module InstanceLaws (group) where

import           Hedgehog

import           GenDiag               (genGD)
import           RenderUtil            (plainConfig, renderG, renderJ, renderN)
import           Tadka

group :: Group
group = Group "wrapper instances"
  [ ("rendering SomeDiagnostic e equals rendering e (all renderers)", prop_someIsTransparent)
  , ("rendering DiagnosticException equals rendering what it wraps",  prop_exceptionIsTransparent)
  ]

prop_someIsTransparent :: Property
prop_someIsTransparent = withTests 100 . property $ do
  d <- forAllWith (const "<generated diagnostic>") (genGD 3)
  renderG plainConfig (SomeDiagnostic d) === renderG plainConfig d
  renderN plainConfig (SomeDiagnostic d) === renderN plainConfig d
  renderJ plainConfig (SomeDiagnostic d) === renderJ plainConfig d

prop_exceptionIsTransparent :: Property
prop_exceptionIsTransparent = withTests 100 . property $ do
  d <- forAllWith (const "<generated diagnostic>") (genGD 3)
  let sd = SomeDiagnostic d
  renderG plainConfig (DiagnosticException sd) === renderG plainConfig sd
  renderJ plainConfig (DiagnosticException sd) === renderJ plainConfig sd
