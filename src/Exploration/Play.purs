module Exploration.Play (Step, Hop, steps, ballPath) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, parentOf)
import Graph.Geometry (Position(..), axisGap)
import Graph.Layout (Canvas, Measured)
import Graph.Model (Node(..))

type Hop = { from :: Measured, to :: Measured }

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

ballPath :: Canvas -> Array Measured -> Hop -> String
ballPath canvas bounds { from, to } = "M" <> point a <> "Q" <> point control <> " " <> point b
  where
  Position a = from.bounds.marker
  Position b = to.bounds.marker
  point p = toString p.x <> " " <> toString p.y
  horizontal = abs (b.x - a.x) > abs (b.y - a.y)
  lift
    | to.node == Care = 0.0
    | to.node == Play = 16.0
    | to.node == JobHuntSimulator = 18.0
    | otherwise = 42.0

  -- Sample the same quadratic we draw. Try short hops first, then bend around captions
  control = at (2.0 * best.bend) 0.5
  best = foldl choose (score (-lift)) [ lift, 0.0, -24.0, 24.0, -60.0, 60.0 ]
  choose current bend
    | current.cost == 0.0 = current
    | otherwise = if candidate.cost < current.cost then candidate else current
      where
      candidate = score bend

  at bend t = if horizontal then { x, y: y + offset } else { x: x + offset, y }
    where
    offset = 4.0 * bend * t * (1.0 - t)
    x = a.x + (b.x - a.x) * t
    y = a.y + (b.y - a.y) * t

  score bend = { bend, cost: foldl sample 0.0 (Array.range 1 15) }
    where
    sample cost i = cost + penalty (at bend (toNumber i / 16.0))

  penalty p
    | p.x < 7.0 || p.y < 7.0 || p.x > canvas.width - 7.0 || p.y > canvas.height - 7.0 = 1000.0
    | otherwise = foldl overlap 0.0 obstacles
      where
      ball = { center: Position p, halfWidth: 6.5, halfHeight: 6.5 }
      overlap total box = total + max 0.0 (-axisGap ball box)

  obstacles = bounds >>= boxes
  boxes { node, bounds: { marker, label, radius } }
    | node == from.node || node == to.node = [ label ]
    | otherwise = [ label, { center: marker, halfWidth: radius, halfHeight: radius } ]
