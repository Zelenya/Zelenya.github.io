module Graph.Navigation (Arrow(..), FocusMove(..), nearest) where

import Prelude

import Data.Array as Array
import Data.Foldable (minimumBy)
import Data.Maybe (Maybe(..))
import Data.Number (abs)
import Graph.Geometry (Offset(..), Position, distance, offsetFrom)
import Graph.Model (Node)

data Arrow = Left | Right | Up | Down

data FocusMove = Home | Towards Arrow

nearest :: Arrow -> Node -> Array { node :: Node, marker :: Position } -> Maybe Node
nearest arrow current markers = do
  source <- Array.find (\entry -> entry.node == current) markers
  let
    candidate { node, marker } = do
      let
        delta@(Offset { x, y }) = offsetFrom source.marker marker
        forward = case arrow of
          Left -> -x
          Right -> x
          Up -> -y
          Down -> y
      -- Stay within 45 degrees of the arrow, even at the edge of the graph.
      if forward > 0.0 && forward >= max (abs x) (abs y)
      then Just { node, separation: distance delta }
      else Nothing
  _.node <$> minimumBy (comparing _.separation) (Array.mapMaybe candidate markers)
