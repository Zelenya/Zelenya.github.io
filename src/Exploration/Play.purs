module Exploration.Play (Step, Route(..), steps, path, hasRoom) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, parentOf)
import Graph.Geometry (Distance(..), Position(..), axisGap, distanceBetween)
import Graph.Layout (Canvas, Measured)
import Graph.Model (Node(..), findNode)
import Graph.Placement (previewLanding)
import Hylograph.Transition.Interpolate (lerpPoint)

data Route = Bounce { from :: Measured, to :: Measured } | Flight Position Measured

type Step = { from :: Node, to :: Node, departure :: Milliseconds, duration :: Milliseconds }

-- Keep the return beat even if one project has moved to a different branch
steps :: Connections -> Array Step
steps connections = case attached JobHuntSimulator, attached JustDraw of
  true, true -> [ hop Play JobHuntSimulator 0.0 175.0, hop JobHuntSimulator JustDraw 175.0 475.0 ]
    <> finish JustDraw
  true, false -> roundTrip JobHuntSimulator
  false, true -> roundTrip JustDraw
  false, false -> [ hop Play Care 0.0 195.0 ]
  where
  attached node = parentOf connections node == Just Play
  hop from to start end =
    { from, to, departure: Milliseconds start, duration: Milliseconds (end - start) }
  roundTrip project = Array.cons (hop Play project 0.0 475.0) (finish project)
  finish project = [ hop project Play 475.0 660.0, hop Play Care 660.0 855.0 ]

-- Check the same landing and curve that the first Play move will use
hasRoom :: Canvas -> Array Measured -> Boolean
hasRoom canvas bounds = fromMaybe false do
  start <- findNode bounds JustDraw
  end <- previewLanding canvas bounds
  pure (plan canvas bounds (Flight start.bounds.marker end)).clear

path :: Canvas -> Array Measured -> Route -> String
path canvas bounds route = (plan canvas bounds route).path

plan :: Canvas -> Array Measured -> Route -> { path :: String, clear :: Boolean }
plan canvas bounds route =
  { path: "M" <> point a <> "Q" <> point control <> " " <> point b, clear: best.cost == 0.0 }
  where
  bounce node
    | node == Care = 0.0
    | node == Play = 16.0
    | node == JobHuntSimulator = 18.0
    | otherwise = 42.0

  -- Keep short reversals close to the point where the pencil turned
  flightLift (Pixels distance) = min 48.0 (distance * 0.4)
  { start: Position a, end: Position b, size, lift } = case route of
    Bounce { from, to } ->
      { start: from.bounds.marker, end: to.bounds.marker, size: 6.5, lift: bounce to.node }
    Flight start to ->
      { start, end, size: to.bounds.radius + 2.0, lift: flightLift (distanceBetween start end) }
      where
      end = to.bounds.marker
  point p = toString p.x <> " " <> toString p.y
  horizontal = abs (b.x - a.x) > abs (b.y - a.y)

  -- Sample the same quadratic we draw. Try short hops first, then bend around captions
  control = at (2.0 * best.bend) 0.5
  best = foldl choose (score (-lift)) ([ lift, 0.0 ] <> bends)
  bends = [ 12.0, 24.0, 36.0, 60.0, 84.0 ] >>= \height -> [ -height, height ]
  choose current bend
    | current.cost == 0.0 = current
    | otherwise = if candidate.cost < current.cost then candidate else current
      where
      candidate = score bend

  at bend t = if horizontal then { x, y: y + offset } else { x: x + offset, y }
    where
    offset = 4.0 * bend * t * (1.0 - t)
    { x, y } = lerpPoint a b t

  score bend = { bend, cost: foldl sample 0.0 (Array.range 1 23) }
    where
    sample cost i = cost + penalty (at bend (toNumber i / 24.0))

  penalty p
    | min p.x (canvas.width - p.x) < size || min p.y (canvas.height - p.y) < size = 1000.0
    | otherwise = foldl overlap 0.0 obstacles
      where
      marker = { center: Position p, halfWidth: size, halfHeight: size }
      overlap total box = total + max 0.0 (-axisGap marker box)

  obstacles = bounds >>= boxes
  boxes { node, bounds: { marker, label, radius } } = case route of
    Bounce { from, to }
      | node == from.node || node == to.node -> [ label ]
      | otherwise -> both
    Flight _ _ -> if node == JustDraw then [] else both
    where
    both = [ label, { center: marker, halfWidth: radius, halfHeight: radius } ]
