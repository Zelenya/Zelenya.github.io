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
  , rectangleGap
  , intersects
  , crosses
  , narrowAngle
  , unitVector
  , zeroOffset
  , stationary
  , addOffsets
  , scale
  , limit
  , offsetFrom
  , translate
  , distance
  )
  where

import Prelude

import Data.Number (abs, cos, sin, sqrt)

newtype Position = Position { x :: Number, y :: Number }
  derive (Eq)

newtype Offset = Offset { x :: Number, y :: Number }
  derive (Eq)

newtype Velocity = Velocity { x :: Number, y :: Number }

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
scale factor (Offset delta) = Offset { x: factor * delta.x, y: factor * delta.y }

limit :: Distance -> Offset -> Offset
limit (Pixels bound) delta =
  let
    Pixels length = distance delta
  in
    if length > bound then scale (bound / length) delta else delta

offsetFrom :: Position -> Position -> Offset
offsetFrom (Position start) (Position end) = Offset { x: end.x - start.x, y: end.y - start.y }

translate :: Position -> Offset -> Position
translate (Position p) (Offset delta) = Position { x: p.x + delta.x, y: p.y + delta.y }

distance :: Offset -> Distance
distance (Offset { x, y }) = Pixels $ sqrt (x * x + y * y)

type Rectangle = { center :: Position, halfWidth :: Number, halfHeight :: Number }

type Segment = { start :: Position, end :: Position }

type NodeBounds =
  { marker :: Position, radius :: Number, label :: Rectangle, footprint :: Rectangle }

nodeBounds :: Position -> Number -> Rectangle -> NodeBounds
nodeBounds marker@(Position m) radius label@{ center: Position c } =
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
  in
    { marker, radius, label, footprint }

-- Negative gaps mean the rectangles overlap on that axis
axisGaps :: Rectangle -> Rectangle -> { x :: Number, y :: Number }
axisGaps a b =
  let
    Offset { x, y } = offsetFrom a.center b.center
  in
    { x: abs x - a.halfWidth - b.halfWidth, y: abs y - a.halfHeight - b.halfHeight }

-- Branch placement needs the full clearance on at least one axis
axisGap :: Rectangle -> Rectangle -> Number
axisGap a b =
  let
    { x, y } = axisGaps a b
  in
    max x y

-- Fading and hit testing also account for the diagonal distance between corners
rectangleGap :: Rectangle -> Rectangle -> Number
rectangleGap a b =
  let
    { x, y } = axisGaps a b
  in
    if x > 0.0 && y > 0.0 then sqrt (x * x + y * y) else max x y

-- Test the two box axes and the normal of the line segment
intersects :: Number -> Segment -> Rectangle -> Boolean
intersects padding { start: Position a, end: Position b } { center: Position p, halfWidth, halfHeight } =
  let
    x = halfWidth + padding
    y = halfHeight + padding
    dx = b.x - a.x
    dy = b.y - a.y
  in
    (a.x <= p.x + x || b.x <= p.x + x)
      && (a.x >= p.x - x || b.x >= p.x - x)
      && (a.y <= p.y + y || b.y <= p.y + y)
      && (a.y >= p.y - y || b.y >= p.y - y)
      && abs ((p.y - a.y) * dx - (p.x - a.x) * dy) <= x * abs dy + y * abs dx

crosses :: Segment -> Segment -> Boolean
crosses a b = opposite a b && opposite b a
  where
  opposite edge other =
    let
      Offset d = offsetFrom edge.start edge.end
      side point =
        let
          Offset p = offsetFrom edge.start point
        in
          d.x * p.y - d.y * p.x
    in
      side other.start * side other.end < 0.0

-- Nearly parallel connections can look like a single line
narrowAngle :: Position -> Position -> Position -> Boolean
narrowAngle origin a b =
  let
    Offset u = offsetFrom origin a
    Offset v = offsetFrom origin b
    tangentThreshold = 0.55
  in
    abs (u.x * v.y - u.y * v.x) < tangentThreshold * (u.x * v.x + u.y * v.y)
