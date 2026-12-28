module Graph.Geometry
  ( Position(..)
  , Offset(..)
  , Velocity(..)
  , Distance(..)
  , Radians(..)
  , Rectangle
  , Segment
  , NodeBounds
  , nodeBounds
  , axisGap
  , square
  , rectangleGap
  , intersects
  , crosses
  , unitVector
  , zeroOffset
  , stationary
  , addOffsets
  , scale
  , limit
  , offsetFrom
  , translate
  , distance
  , distanceBetween
  )
  where

import Data.Number (abs, cos, max, min, sin, sqrt)
import Hylograph.Transition.Interpolate (Point)
import Prelude hiding (max, min)

newtype Position = Position Point
  derive (Eq)

newtype Offset = Offset Point
  derive (Eq)

newtype Velocity = Velocity Point

newtype Distance = Pixels Number
  derive (Eq, Ord)

newtype Radians = Radians Number

unitVector :: Radians -> Offset
unitVector (Radians angle) = Offset { x: cos angle, y: sin angle }

zeroOffset :: Offset
zeroOffset = Offset { x: 0.0, y: 0.0 }

stationary :: Velocity
stationary = Velocity { x: 0.0, y: 0.0 }

addOffsets :: Offset -> Offset -> Offset
addOffsets (Offset a) (Offset b) = Offset { x: a.x + b.x, y: a.y + b.y }

scale :: Number -> Offset -> Offset
scale factor (Offset { x, y }) = Offset { x: factor * x, y: factor * y }

limit :: Distance -> Offset -> Offset
limit (Pixels bound) delta = if length > bound then scale (bound / length) delta else delta
  where
  Pixels length = distance delta

offsetFrom :: Position -> Position -> Offset
offsetFrom (Position start) (Position end) = Offset { x: end.x - start.x, y: end.y - start.y }

translate :: Position -> Offset -> Position
translate (Position p) (Offset delta) = Position { x: p.x + delta.x, y: p.y + delta.y }

distance :: Offset -> Distance
distance (Offset { x, y }) = Pixels $ sqrt (x * x + y * y)

distanceBetween :: Position -> Position -> Distance
distanceBetween a b = distance (offsetFrom a b)

type Rectangle = { center :: Position, halfWidth :: Number, halfHeight :: Number }

type Segment = { start :: Position, end :: Position }

type NodeBounds =
  { marker :: Position, radius :: Number, label :: Rectangle, footprint :: Rectangle }

nodeBounds :: Position -> Number -> Rectangle -> NodeBounds
nodeBounds marker@(Position m) radius label@{ center: Position c } = do
  let
    left = min (m.x - radius) (c.x - label.halfWidth)
    right = max (m.x + radius) (c.x + label.halfWidth)
    top = min (m.y - radius) (c.y - label.halfHeight)
    bottom = max (m.y + radius) (c.y + label.halfHeight)
    footprint =
      { center: Position { x: (left + right) / 2.0, y: (top + bottom) / 2.0 }
      , halfWidth: (right - left) / 2.0
      , halfHeight: (bottom - top) / 2.0
      }
  { marker, radius, label, footprint }

-- Negative gaps mean the rectangles overlap on that axis
axisGaps :: Rectangle -> Rectangle -> Point
axisGaps a@{ center: Position p } b@{ center: Position q } =
  { x: abs (q.x - p.x) - a.halfWidth - b.halfWidth
  , y: abs (q.y - p.y) - a.halfHeight - b.halfHeight
  }

-- Branch placement needs the full clearance on at least one axis
axisGap :: Rectangle -> Rectangle -> Number
axisGap a b = max x y
  where
  { x, y } = axisGaps a b

-- Fading and hit testing also account for the diagonal distance between corners
rectangleGap :: Rectangle -> Rectangle -> Number
rectangleGap a b = if x > 0.0 && y > 0.0 then sqrt (x * x + y * y) else max x y
  where
  { x, y } = axisGaps a b

-- Test the two box axes and the normal of the line segment
intersects :: Number -> Segment -> Rectangle -> Boolean
intersects padding { start: Position a, end: Position b } box =
  overlaps a.x b.x p.x x && overlaps a.y b.y p.y y && overlapsNormal
  where
  Position p = box.center
  overlaps u v c half = min u v <= c + half && max u v >= c - half
  x = box.halfWidth + padding
  y = box.halfHeight + padding
  dx = b.x - a.x
  dy = b.y - a.y
  overlapsNormal = abs ((p.y - a.y) * dx - (p.x - a.x) * dy) <= x * abs dy + y * abs dx

square :: Position -> Number -> Rectangle
square center half = { center, halfWidth: half, halfHeight: half }

crosses :: Segment -> Segment -> Boolean
crosses a b = opposite a b && opposite b a
  where
  opposite { start: Position p, end: Position q } other = side other.start * side other.end < 0.0
    where
    side (Position r) = (q.x - p.x) * (r.y - p.y) - (q.y - p.y) * (r.x - p.x)
