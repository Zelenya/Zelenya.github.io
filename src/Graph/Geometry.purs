module Graph.Geometry
  ( Position(..)
  , Offset(..)
  , Velocity(..)
  , Distance(..)
  , zeroOffset
  , stationary
  , offsetFrom
  , translate
  , distance
  , speed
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

offsetFrom :: Position -> Position -> Offset
offsetFrom (Position start) (Position end) = Offset { x: end.x - start.x, y: end.y - start.y }

translate :: Position -> Offset -> Position
translate (Position p) (Offset delta) = Position { x: p.x + delta.x, y: p.y + delta.y }

magnitude :: { x :: Number, y :: Number } -> Number
magnitude { x, y } = sqrt (x * x + y * y)

distance :: Offset -> Distance
distance (Offset delta) = Pixels (magnitude delta)

-- CSS pixels per millisecond
speed :: Velocity -> Number
speed (Velocity velocity) = magnitude velocity
