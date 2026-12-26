module Graph.Geometry
  ( Position(..)
  , Offset(..)
  , Velocity(..)
  , Distance(..)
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

import Data.Number (sqrt)

newtype Position = Position { x :: Number, y :: Number }
  derive (Eq)

newtype Offset = Offset { x :: Number, y :: Number }
  derive (Eq)

newtype Velocity = Velocity { x :: Number, y :: Number }

newtype Distance = Pixels Number
  derive (Eq, Ord)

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
