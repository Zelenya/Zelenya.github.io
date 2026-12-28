module Physics.Motion
  ( Steps
  , Relation(..)
  , relation
  , isDescendant
  , parentInfluence
  , branchForces
  , linkStrength
  , spring
  , settlingDuration
  , smoothstep
  , returnFactor
  )
  where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (exp, sqrt)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, lineage, parentOf)
import Graph.Geometry (Distance(..))
import Graph.Layout (Viewport(..))
import Graph.Model (Node(..))
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Transition.Tick (Easing, easeInCubic)

newtype Steps = Steps Int

derive newtype instance Eq Steps

data Relation = Held | Descendant Steps | Parent | Independent
  derive (Eq)

relation :: Connections -> Node -> Node -> Relation
relation connections held node
  | held == Care || node == Care = Independent
  | held == node = Held
  | parentOf connections held == Just node = Parent
  | otherwise = case Array.elemIndex held (lineage connections node) of
    Just down -> Descendant (Steps down)
    Nothing -> Independent

-- The same distance down the tree controls the pull and the delay on return.
depth :: Relation -> Number
depth = case _ of
  Descendant (Steps steps) -> toNumber steps
  Held -> 0.0
  Parent -> 0.0
  Independent -> 0.0

isDescendant :: Relation -> Boolean
isDescendant role = depth role > 0.0

parentInfluence :: Viewport -> Distance -> Number
parentInfluence viewport (Pixels travel) = do
  let
    reach = if viewport == Mobile then 48.0 else 76.0
    influence = 0.16
    e = exp (-2.0 * travel / reach)
  if travel <= 0.0 then influence else influence * reach * (1.0 - e) / ((1.0 + e) * travel)

branchForces ::
  forall row. Viewport -> Distance -> { shortening :: Number, spread :: ManyBody.Config row }
branchForces viewport (Pixels travel) = do
  let
    { fullSwing, repulsion } = case viewport of
      Mobile -> { fullSwing: 80.0, repulsion: -520.0 }
      Desktop -> { fullSwing: 125.0, repulsion: -840.0 }
    activity = min 1.0 (travel / fullSwing)
    spread =
      ManyBody.defaultConfig
        { strength = const (repulsion * activity * activity)
        , distanceMin = 36.0
        , distanceMax = 132.0
        }
  { shortening: 0.18 * activity, spread }

-- A stretched link pulls, a shortening one lets the parent pass
linkStrength :: { restLength :: Distance, currentLength :: Distance } -> Number
linkStrength { restLength: Pixels rest, currentLength: Pixels current }
  | current < rest = 0.055 * current / rest
  | otherwise = 1.85

spring :: Milliseconds -> Relation -> { retention :: Number, strength :: Number }
spring (Milliseconds elapsed) role = do
  let
    rate = 0.032 / (1.0 + 0.22 * max 0.0 (depth role - 1.0))
    retention = exp (-rate * elapsed)
    strength = if role == Held || isDescendant role then 0.46 else 0.26
  { retention, strength: strength * rate * elapsed * (1.0 - retention) }

settlingDuration :: Distance -> Milliseconds
settlingDuration (Pixels travel) = Milliseconds $ clamp 435.0 1120.0 (360.0 + 24.0 * sqrt travel)

smoothstep :: Easing
smoothstep t = t * t * (3.0 - 2.0 * t)

returnFactor :: Relation -> Easing
returnFactor role progress = do
  let
    delay = min 0.08 (0.035 * depth role)
    t = clamp 0.0 1.0 ((progress - delay) / (1.0 - delay))
  easeInCubic (1.0 - t) * (1.0 + 3.0 * t)
