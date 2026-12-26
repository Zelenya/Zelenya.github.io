module Test.Graph.GeometryHelpers (pixels, clips) where

import Prelude

import Data.Int (toNumber)
import Graph.Geometry (Position(..), Rectangle, Segment)
import Test.QuickCheck.Gen (Gen, chooseInt)

pixels :: Int -> Int -> Gen Number
pixels low high = toNumber <$> chooseInt low high

-- Independent check for both intersection and placement using parametric clipping
clips :: Segment -> Rectangle -> Boolean
clips { start: Position a, end: Position b } { center: Position c, halfWidth, halfHeight } =
  let
    clip x y lo hi
      | x == y =
        if x >= lo && x <= hi then { enter: 0.0, leave: 1.0 } else { enter: 1.0, leave: 0.0 }
      | otherwise =
        let
          u = (lo - x) / (y - x)
          v = (hi - x) / (y - x)
        in
          { enter: max 0.0 (min u v), leave: min 1.0 (max u v) }
    xRange = clip a.x b.x (c.x - halfWidth) (c.x + halfWidth)
    yRange = clip a.y b.y (c.y - halfHeight) (c.y + halfHeight)
  in
    max xRange.enter yRange.enter <= min xRange.leave yRange.leave
