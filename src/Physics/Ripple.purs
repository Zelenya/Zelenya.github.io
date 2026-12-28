module Physics.Ripple (Source(..), Wave(..), Ring, sweep, advance, active, ring, displacement) where

import Prelude

import Data.Maybe (Maybe(..), isJust)
import Data.Number (pow)
import Data.Time.Duration (Milliseconds(..))
import Graph.Geometry (Distance(..), Offset(..), Position)
import Graph.Geometry as Geometry
import Hylograph.Transition.Tick (easeOutQuad, lerp)
import Physics.Motion (smoothstep)

data Source = Pointer | ProjectPointer | Drag

-- After a pass the dot must be clear of the pointer before it can respond again
data Wave = Ready | Passing Milliseconds (Maybe Offset) | Latched
  derive (Eq)

type Ring = { inset :: Number, opacity :: Number, scale :: Number }

envelope :: Number -> Number
envelope age
  | age <= 0.0 || age >= 320.0 = 0.0
  | age < 95.0 = smoothstep (age / 95.0)
  | otherwise = 1.0 - smoothstep ((age - 95.0) / 225.0)

-- Check the whole path so a fast pointer can't skip a dot
-- Keep the first direction so the ripple doesn't reverse at the center
sweep :: Source -> Milliseconds -> Position -> Position -> Position -> Number -> Wave -> Wave
sweep source now from to = do
  let
    path = Geometry.offsetFrom from to
    Pixels travel = Geometry.distance path
    { reach, strength } = case source of
      Pointer -> { reach: 17.0, strength: Just 7.0 }
      ProjectPointer -> { reach: 9.0, strength: Nothing }
      Drag -> { reach: 30.0, strength: Just 10.0 }
    minTravel = 0.75
    axis@(Offset direction) = Geometry.scale (1.0 / max minTravel travel) path
    encounter point range = do
      let
        relative@(Offset delta) = Geometry.offsetFrom from point
        ahead = delta.x * direction.x + delta.y * direction.y
        nearest = Geometry.translate from (Geometry.scale (min travel ahead) axis)
      if ahead < 0.0 || Geometry.distanceBetween nearest point > Pixels range
      then Ready
      else Passing now $ strength <#> \force -> do
        let
          side = Geometry.addOffsets relative (Geometry.scale (-ahead) axis)
          Pixels gap = Geometry.distance side
          normal =
            Geometry.addOffsets (Geometry.scale 0.72 axis) (Geometry.scale (1.0 / range) side)
          Pixels magnitude = Geometry.distance normal
          amount = force * (1.0 - 0.66 * smoothstep (min 1.0 (gap / range)))
        Geometry.scale (amount / magnitude) normal
  if travel < minTravel
  then \_ _ wave -> wave
  else \point radius -> do
    let
      range = reach + radius
    case _ of
      Ready -> encounter point range
      wave@(Passing _ _) -> wave
      -- A single sample can cross the entire dot after pausing outside it
      Latched
        | Geometry.distanceBetween from point > Pixels (range + 20.0) -> encounter point range
        | Geometry.distanceBetween to point > Pixels (range + 20.0) -> Ready
        | otherwise -> Latched

active :: Wave -> Boolean
active wave
  | Passing _ _ <- wave = true
  | otherwise = false

advance :: forall r. Milliseconds -> { wave :: Wave | r } -> { wave :: Wave | r }
advance (Milliseconds now) body
  | Passing (Milliseconds began) _ <- body.wave, now - began >= 370.0 = body { wave = Latched }
  | otherwise = body

ring :: Milliseconds -> Wave -> Maybe Ring
ring (Milliseconds now) wave
  | Passing (Milliseconds began) offset <- wave, now - began < 335.0 = Just
    { inset: lerp (-3.0) (if moving then -19.0 else -11.0) (easeOutQuad f)
    , opacity: (if moving then 0.76 else approachOpacity) * fade
    , scale: if moving then 1.0 + 0.15 * envelope age else 1.0
    }
    where
    age = now - began
    f = age / 335.0
    moving = isJust offset
    -- A stationary drawing peaks at 40% opacity one fifth of the way through the ripple.
    approachOpacity = 0.4 / pow 0.8 1.3
    fade = min 1.0 (f * 5.0) * pow (1.0 - f) 1.3
  | otherwise = Nothing

displacement :: Milliseconds -> Milliseconds -> Offset -> { marker :: Offset, label :: Offset }
displacement (Milliseconds now) (Milliseconds began) vector = do
  let
    age = now - began
  { marker: Geometry.scale (envelope age) vector
  , label: Geometry.scale (0.55 * envelope (age - 45.0)) vector
  }
