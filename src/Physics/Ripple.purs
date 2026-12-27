module Physics.Ripple (Source(..), Wave(..), Ring, sweep, advance, active, ring, displacement) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Number (pow)
import Data.Time.Duration (Milliseconds(..))
import Graph.Geometry
  ( Distance(..)
  , Offset(..)
  , Position
  , addOffsets
  , distance
  , distanceBetween
  , offsetFrom
  , scale
  , translate
  )
import Hylograph.Transition.Tick (easeOutQuad, lerp)
import Physics.Motion (smoothstep)

data Source = Pointer | Drag

-- After a pass the dot must be clear of the pointer before it can respond again
data Wave = Ready | Passing Milliseconds Offset | Latched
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
    path = offsetFrom from to
    Pixels travel = distance path
    { reach, strength } = case source of
      Pointer -> { reach: 17.0, strength: 7.0 }
      Drag -> { reach: 30.0, strength: 10.0 }
    minTravel = 0.75
    axis@(Offset direction) = scale (1.0 / max minTravel travel) path
    encounter point range = do
      let
        relative@(Offset delta) = offsetFrom from point
        ahead = delta.x * direction.x + delta.y * direction.y
        nearest = translate from (scale (min travel ahead) axis)
      if ahead < 0.0 || distanceBetween nearest point > Pixels range
      then Ready
      else do
        let
          side = addOffsets relative (scale (-ahead) axis)
          Pixels gap = distance side
          normal = addOffsets (scale 0.72 axis) (scale (1.0 / range) side)
          Pixels magnitude = distance normal
          amount = strength * (1.0 - 0.66 * smoothstep (min 1.0 (gap / range)))
        Passing now (scale (amount / magnitude) normal)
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
        | distanceBetween from point > Pixels (range + 20.0) -> encounter point range
        | distanceBetween to point > Pixels (range + 20.0) -> Ready
        | otherwise -> Latched

active :: Wave -> Boolean
active = case _ of
  Ready -> false
  Passing _ _ -> true
  Latched -> false

advance :: Milliseconds -> Wave -> Wave
advance (Milliseconds now) = case _ of
  wave@(Passing (Milliseconds began) _) -> if now - began >= 370.0 then Latched else wave
  Ready -> Ready
  Latched -> Latched

ring :: Milliseconds -> Wave -> Maybe Ring
ring (Milliseconds now) = case _ of
  Passing (Milliseconds began) _
    | now - began < 335.0 -> do
      let
        age = now - began
        f = age / 335.0
        u = 1.0 - f
      Just
        { inset: lerp (-3.0) (-19.0) (easeOutQuad f)
        , opacity: 0.76 * min 1.0 (f * 5.0) * pow u 1.3
        , scale: 1.0 + 0.15 * envelope age
        }
  Passing _ _ -> Nothing
  Ready -> Nothing
  Latched -> Nothing

displacement :: Milliseconds -> Milliseconds -> Offset -> { marker :: Offset, label :: Offset }
displacement (Milliseconds now) (Milliseconds began) vector = do
  let
    age = now - began
  { marker: scale (envelope age) vector, label: scale (0.55 * envelope (age - 45.0)) vector }
