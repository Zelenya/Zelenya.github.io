module Physics.Motion
  ( Steps
  , Relation(..)
  , relation
  , isDescendant
  , Progress(..)
  , MotionSettings
  , motionSettings
  , parentInfluence
  , branchForces
  , linkStrength
  , separation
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

isDescendant :: Relation -> Boolean
isDescendant = case _ of
  Descendant _ -> true
  Held -> false
  Parent -> false
  Independent -> false

newtype Progress = Progress Number

type MotionSettings =
  { parentReach :: Distance, fullSwingDistance :: Distance, repulsion :: Number }

motionSettings :: Viewport -> MotionSettings
motionSettings = case _ of
  Mobile -> { parentReach: Pixels 48.0, fullSwingDistance: Pixels 80.0, repulsion: 520.0 }
  Desktop -> { parentReach: Pixels 76.0, fullSwingDistance: Pixels 125.0, repulsion: 840.0 }

initialParentInfluence :: Number
initialParentInfluence = 0.16

parentInfluence :: MotionSettings -> Distance -> Number
parentInfluence { parentReach: Pixels reach } (Pixels travel)
  | travel <= 0.0 = initialParentInfluence
  | otherwise = do
    let
      e = exp (-2.0 * travel / reach)
    initialParentInfluence * reach * (1.0 - e) / ((1.0 + e) * travel)

branchForces ::
  MotionSettings ->
  Distance ->
  { shortening :: Number, repulsion :: Number, distanceMin :: Distance, distanceMax :: Distance }
branchForces { fullSwingDistance: Pixels scale, repulsion } (Pixels travel) = do
  let
    activity = min 1.0 (travel / scale)
  { shortening: 0.18 * activity
  , repulsion: -repulsion * activity * activity
  , distanceMin: Pixels 36.0
  , distanceMax: Pixels 132.0
  }

-- A stretched link pulls, a shortening one lets the parent pass
linkStrength :: { restLength :: Distance, currentLength :: Distance } -> Number
linkStrength { restLength: Pixels rest, currentLength: Pixels current } = do
  let
    compression = 0.055
    tension = 1.85
  if current < rest then compression * current / rest else tension

separation :: { padding :: Distance, maxPush :: Number, multiplier :: Number }
separation = { padding: Pixels 8.0, maxPush: 0.45, multiplier: 3.4 }

spring :: Milliseconds -> Relation -> { retention :: Number, strength :: Number }
spring (Milliseconds elapsed) role = do
  let
    baseRate = 0.032
    delayPerStep = 0.22
    activeStrength = 0.46
    softStrength = 0.26
    steps = case role of
      Held -> 0
      Descendant (Steps depth) -> depth
      Parent -> 1
      Independent -> 1
    rate = baseRate / (1.0 + delayPerStep * toNumber (max 0 (steps - 1)))
    retention = exp (-rate * elapsed)
    strength = case role of
      Parent -> softStrength
      Independent -> softStrength
      Held -> activeStrength
      Descendant _ -> activeStrength
  { retention, strength: strength * rate * elapsed * (1.0 - retention) }

settlingDuration :: Distance -> Milliseconds
settlingDuration (Pixels travel) = do
  let
    shortest = 435.0
    longest = 1120.0
    base = 360.0
    scale = 24.0
  Milliseconds $ clamp shortest longest (base + scale * sqrt travel)

smoothstep :: Number -> Number
smoothstep t = t * t * (3.0 - 2.0 * t)

returnFactor :: Relation -> Progress -> Number
returnFactor role (Progress progress) = do
  let
    delayPerLevel = 0.035
    maxDelay = 0.08
    delay = case role of
      Descendant (Steps depth) -> min maxDelay (delayPerLevel * toNumber depth)
      Parent -> 0.0
      Held -> 0.0
      Independent -> 0.0
    t = clamp 0.0 1.0 ((progress - delay) / (1.0 - delay))
    u = 1.0 - t
  u * u * u * (1.0 + 3.0 * t)
