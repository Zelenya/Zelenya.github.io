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
  , relaxedLinkScale
  , returnLinkScale
  , separation
  , velocitySmoothing
  , spring
  , glide
  , settlingDuration
  , returnFactor
  )
  where

import Prelude

import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (exp, sqrt)
import Data.Time.Duration (Milliseconds(..))
import Graph.Geometry (Distance(..), Offset(..), Velocity(..), speed)
import Graph.Layout (Viewport(..))
import Graph.Model (Node(..), describe)

newtype Steps = Steps Int

derive newtype instance Eq Steps

data Relation = Held | Descendant Steps | Parent | Independent
  derive (Eq)

relation :: Node -> Node -> Relation
relation held node
  | held == Care || node == Care = Independent
  | held == node = Held
  | (describe held).mainParent == Just node = Parent
  | otherwise = case Array.elemIndex held (pathToRoot node) of
    Just down -> Descendant (Steps down)
    Nothing -> Independent

pathToRoot :: Node -> Array Node
pathToRoot node = Array.cons node case (describe node).mainParent of
  Nothing -> []
  Just parent -> pathToRoot parent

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
  | otherwise =
    let
      e = exp (-2.0 * travel / reach)
    in
      initialParentInfluence * reach * (1.0 - e) / ((1.0 + e) * travel)

branchForces ::
  MotionSettings -> Distance ->
  { shortening :: Number, repulsion :: Number, distanceMin :: Distance, distanceMax :: Distance }
branchForces { fullSwingDistance: Pixels scale, repulsion } (Pixels travel) =
  let
    activity = min 1.0 (travel / scale)
  in
    { shortening: 0.18 * activity
    , repulsion: -repulsion * activity * activity
    , distanceMin: Pixels 36.0
    , distanceMax: Pixels 132.0
    }

-- A stretched link pulls, a shortening one lets the parent pass
linkStrength :: { restLength :: Distance, currentLength :: Distance } -> Number
linkStrength { restLength: Pixels rest, currentLength: Pixels current } =
  let
    compression = 0.055
    tension = 1.85
  in
    if current < rest then compression * current / rest else tension

relaxedLinkScale :: Number
relaxedLinkScale = 0.7

returnLinkScale :: Progress -> Number
returnLinkScale (Progress progress) =
  let
    restoreBy = 0.25
  in
    relaxedLinkScale * min 1.0 (progress / restoreBy)

separation :: { padding :: Distance, maxPush :: Number, multiplier :: Number }
separation = { padding: Pixels 8.0, maxPush: 0.45, multiplier: 3.4 }

velocitySmoothing :: Milliseconds
velocitySmoothing = Milliseconds 34.0

spring :: Milliseconds -> Relation -> { retention :: Number, strength :: Number }
spring (Milliseconds elapsed) role =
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
  in
    { retention, strength: strength * rate * elapsed * (1.0 - retention) }

glide :: Milliseconds -> Velocity -> Offset
glide (Milliseconds elapsed) velocity@(Velocity v) =
  let
    decayTime = 50.0
    maxSpeed = 1.2
    travel = elapsed * exp (-elapsed / decayTime)
    scale = travel / max 1.0 (speed velocity / maxSpeed)
  in
    Offset { x: v.x * scale, y: v.y * scale }

settlingDuration :: Distance -> Milliseconds
settlingDuration (Pixels travel) =
  let
    shortest = 435.0
    longest = 1120.0
    base = 360.0
    scale = 24.0
  in
    Milliseconds $ clamp shortest longest (base + scale * sqrt travel)

returnFactor :: Relation -> Progress -> Number
returnFactor role (Progress progress) =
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
  in
    u * u * u * (1.0 + 3.0 * t)
