module Physics.Motion
  ( Relation(..)
  , following
  , relation
  , parentInfluence
  , branchForces
  , linkStrength
  , spring
  , settling
  , smoothstep
  , returnFactor
  )
  where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), isJust)
import Data.Number (exp, sqrt)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, lineage, parentOf)
import Graph.Geometry (Distance(..))
import Graph.Layout (Viewport(..))
import Graph.Model (Node(..))
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Transition.Tick (Easing, Progress, easeInCubic, lerpClamped)

data Relation = Held | Descendant Node Int | Parent | Independent
  derive (Eq)

following :: Relation -> Maybe Node
following role
  | Descendant parent _ <- role = Just parent
  | otherwise = Nothing

relation :: Connections -> Node -> Node -> Relation
relation connections held node
  | held == Care || node == Care = Independent
  | held == node = Held
  | parentOf connections held == Just node = Parent
  | otherwise = case parentOf connections node, Array.elemIndex held (lineage connections node) of
    Just parent, Just steps -> Descendant parent steps
    _, _ -> Independent

-- The same distance down the tree controls the pull and the delay on return.
depth :: Relation -> Number
depth role
  | Descendant _ steps <- role = toNumber steps
  | otherwise = 0.0

parentInfluence :: Viewport -> Distance -> Number
parentInfluence viewport (Pixels travel) =
  if travel <= 0.0 then influence else influence * reach * (1.0 - e) / ((1.0 + e) * travel)
  where
  influence = 0.16
  reach = if viewport == Mobile then 48.0 else 76.0
  e = exp (-2.0 * travel / reach)

branchForces ::
  forall row. Viewport -> Distance -> { shortening :: Number, spread :: ManyBody.Config row }
branchForces viewport (Pixels travel) = { shortening: 0.18 * activity, spread }
  where
  fullSwing = if viewport == Mobile then 80.0 else 125.0
  repulsion = if viewport == Mobile then -520.0 else -840.0
  activity = lerpClamped 0.0 1.0 (travel / fullSwing)
  strength = const (repulsion * activity * activity)
  spread = ManyBody.defaultConfig { strength = strength, distanceMin = 36.0, distanceMax = 132.0 }

-- A stretched link pulls, a shortening one lets the parent pass
linkStrength :: Distance -> Distance -> Number
linkStrength (Pixels rest) (Pixels current)
  | current < rest = 0.055 * current / rest
  | otherwise = 1.85

spring :: Milliseconds -> Relation -> { retention :: Number, strength :: Number }
spring (Milliseconds elapsed) role = do
  let
    rate = 0.032 / (1.0 + 0.22 * max 0.0 (depth role - 1.0))
    retention = exp (-rate * elapsed)
    strength = if role == Held || isJust (following role) then 0.46 else 0.26
  { retention, strength: strength * rate * elapsed * (1.0 - retention) }

-- Sample from the original release time even if a second grab takes over one branch.
settling :: Milliseconds -> Distance -> Milliseconds -> Progress
settling (Milliseconds start) (Pixels travel) = sample
  where
  duration = clamp 435.0 1120.0 (360.0 + 24.0 * sqrt travel)
  sample (Milliseconds now) = clamp 0.0 1.0 ((now - start) / duration)

smoothstep :: Easing
smoothstep t = t * t * (3.0 - 2.0 * t)

returnFactor :: Relation -> Easing
returnFactor role progress = easeInCubic (1.0 - t) * (1.0 + 3.0 * t)
  where
  delay = min 0.08 (0.035 * depth role)
  t = clamp 0.0 1.0 ((progress - delay) / (1.0 - delay))
