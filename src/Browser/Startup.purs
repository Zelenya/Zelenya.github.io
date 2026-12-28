module Browser.Startup (observe) where

import Prelude

import Effect (Effect)
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn2)
import Web.DOM.Element (Element)

type Settings = { mobile :: Boolean, reduced :: Boolean }

foreign import observeImpl :: EffectFn2 Element (EffectFn1 Settings Unit) Unit

observe :: Element -> (Settings -> Effect Unit) -> Effect Unit
observe canvas measure = runEffectFn2 observeImpl canvas (mkEffectFn1 measure)
