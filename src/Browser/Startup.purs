module Browser.Startup (observe) where

import Prelude

import Browser.View as View
import Data.Foldable (for_)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, EffectFn2, EffectFn3, mkEffectFn1, runEffectFn2, runEffectFn3)
import Hylograph.Transition.RAF as RAF
import Web.DOM.DOMTokenList (DOMTokenList)
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..), querySelector)

type Settings = { mobile :: Boolean, reduced :: Boolean }

foreign import rootClassesImpl :: Effect DOMTokenList
foreign import onInputImpl :: EffectFn2 Element (Effect Unit) Unit
foreign import awaitMeasurementsImpl :: EffectFn3 Element Milliseconds (EffectFn1 Boolean Unit) Unit
foreign import afterAnimationsImpl :: EffectFn2 Element (Effect Unit) Unit
foreign import observeLayoutImpl :: EffectFn2 Element (EffectFn1 Settings Unit) Unit

data Phase = Waiting | Skipping | Entering | Finished
  derive (Eq)

nextFrame :: Effect Unit -> Effect Unit
nextFrame action = void $ RAF.requestAnimationFrame (const action)

observe :: Element -> (Settings -> Effect Unit) -> Effect Unit
observe canvas measure = do
  root <- rootClassesImpl
  phase <- Ref.new Waiting
  let
    finish = do
      Ref.write Finished phase
      Token.remove root "starting"
      Token.remove root "opening"
    -- Ending startup before layout would flash the fallback list
    interrupt = Ref.read phase >>= case _ of
      Waiting -> Ref.write Skipping phase
      Skipping -> pure unit
      Entering -> finish
      Finished -> pure unit
    enter = do
      current <- Ref.read phase
      when (current == Entering) do
        covered <- Token.contains root "starting"
        if covered
        then do
          Token.remove root "starting"
          Token.add root "opening"
          runEffectFn2 afterAnimationsImpl canvas finish
        else finish
    update settings = Ref.read phase >>= case _ of
      Finished -> measure settings
      Entering -> finish *> measure settings
      Skipping -> measure settings *> finish
      Waiting -> do
        measure settings
        -- Measurement can trigger focus and cancel the entrance
        current <- Ref.read phase
        if settings.reduced || current == Skipping
        then finish
        else do
          Ref.write Entering phase
          nextFrame enter
  runEffectFn2 onInputImpl canvas interrupt
  caption <- querySelector (QuerySelector ".care .label") (Element.toParentNode canvas)
  for_ caption \label -> do
    now <- RAF.performanceNow
    -- Leave time for layout before the two-second fallback
    let
      remaining = Milliseconds (max 0.0 (1500.0 - now))
    runEffectFn3 awaitMeasurementsImpl label remaining $ mkEffectFn1 \loaded -> do
      unless loaded $ View.useFallbackFont canvas
      -- Cached fonts can let layout block the first paint of Care
      nextFrame $ runEffectFn2 observeLayoutImpl canvas (mkEffectFn1 update)
