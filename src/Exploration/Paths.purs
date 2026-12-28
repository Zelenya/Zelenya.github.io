module Exploration.Paths
  ( Step
  , Stroke
  , Route(..)
  , artSteps
  , playSteps
  , wavePath
  , signature
  , hasRoom
  , plan
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, pi, sin)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, edges, parentOf)
import Graph.Geometry
  (Distance(..), Position(..), Offset(..), axisGap, distanceBetween, offsetFrom, square)
import Graph.Layout (Canvas, Measured)
import Graph.Model (Node(..), findNode)
import Graph.Placement (previewLanding)
import Hylograph.Expr.Path.Generators (genPolylinePath)
import Hylograph.Transition.Interpolate (Point, lerpPoint)
import Physics.Spacing (labelPadding)

type Stroke = { from :: Measured, to :: Measured }

data Route = Bounce Stroke | Flight Position Measured

type Step = { from :: Node, to :: Node, departure :: Milliseconds, duration :: Milliseconds }

quadratic :: Point -> Point -> Point -> String
quadratic a control b = "M" <> point a <> "Q" <> point control <> " " <> point b
  where
  point p = toString p.x <> " " <> toString p.y

-- Drawing can move away from Art, taking its links with it
artSteps :: Connections -> Array Step
artSteps connections = map trace (Array.filter included (edges connections))
  where
  includesDrawing = parentOf connections Drawing == Just Art
  included { parent } = parent == Art || (includesDrawing && parent == Drawing)
  trace { parent, child } =
    { from: parent, to: child, departure: Milliseconds delay, duration: Milliseconds 330.0 }
    where
    delay
      | parent == Drawing = if child == Behance then 680.0 else 440.0
      | child == Drawing = 110.0
      | otherwise = 0.0

-- Taper the wave at both ends so it meets the edge of each marker
wavePath :: Stroke -> String
wavePath { from, to } = genPolylinePath (map point (Array.range 0 36))
  where
  Position start = from.bounds.marker
  Position end = to.bounds.marker
  Offset delta = offsetFrom from.bounds.marker to.bounds.marker
  Pixels length = distanceBetween from.bounds.marker to.bounds.marker
  inset = from.bounds.radius + 2.0
  span = max 0.0 (length - inset - to.bounds.radius - 2.0)
  amplitude = if from.node == Drawing then 3.0 else 9.0
  height = min 0.08 (amplitude / max 1.0 length)

  point i = { x, y }
    where
    t = toNumber i / 36.0
    along = (inset + t * span) / max 1.0 length
    wave = height * sin (pi * t) * sin (4.0 * pi * t)
    base = lerpPoint start end along
    x = base.x - delta.y * wave
    y = base.y + delta.x * wave

-- Join the Art marker to the nearer end of the handwritten underline
signature :: Measured -> { curl :: String, start :: String }
signature { bounds: { marker: Position dot, label } } =
  { curl: quadratic dot { x: dot.x, y } { x, y }, start: if fromRight then "-1" else "1" }
  where
  Position center = label.center
  fromRight = dot.x > center.x
  width = label.halfWidth - labelPadding
  x = if fromRight then center.x + width else center.x - width
  y = center.y + label.halfHeight - labelPadding + if fromRight then 2.0 else 4.0

-- Keep the return beat even if one project has moved to a different branch
playSteps :: Connections -> Array Step
playSteps connections = case attached JobHuntSimulator, attached JustDraw of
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

plan :: Canvas -> Array Measured -> Route -> { path :: String, clear :: Boolean }
plan canvas bounds route = { path: quadratic a control b, clear: best.cost == 0.0 }
  where
  bounce node
    | node == Care = 0.0
    | node == Play = 16.0
    | node == JobHuntSimulator = 18.0
    | otherwise = 42.0

  -- Keep short reversals close to the point where the pencil turned
  { start: Position a, end: Position b, size, lift } = case route of
    Bounce { from, to } ->
      { start: from.bounds.marker, end: to.bounds.marker, size: 6.5, lift: bounce to.node }
    Flight start to -> { start, end, size: to.bounds.radius + 2.0, lift: min 48.0 (distance * 0.4) }
      where
      end = to.bounds.marker
      Pixels distance = distanceBetween start end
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
      marker = square (Position p) size
      overlap total box = total + max 0.0 (-axisGap marker box)

  obstacles = bounds >>= boxes
  boxes { node, bounds: { marker, label, radius } } = case route of
    Bounce { from, to }
      | node == from.node || node == to.node -> [ label ]
      | otherwise -> both
    Flight _ _ -> if node == JustDraw then [] else both
    where
    both = [ label, square marker radius ]
