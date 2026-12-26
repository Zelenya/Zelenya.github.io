module Physics.Magnet (Drag, selectTarget, attract) where

import Prelude

import Data.Array as Array
import Data.Foldable (minimumBy)
import Data.Maybe (Maybe(..))
import Graph.Geometry (Distance(..), Position, distance, offsetFrom, rectangleGap, scale, translate)
import Graph.Layout (Viewport(..))
import Graph.Model (Node(..))
import Physics.Spacing (Located)

type Drag =
  { viewport :: Viewport
  , pointer :: Position
  , travel :: Distance
  , held :: Node
  , previous :: Maybe Node
  , availableParents :: Array Node
  }

-- Touching either the label or the marker counts as a hit
distanceTo :: Located -> Position -> Distance
distanceTo item point = do
  let
    Pixels toCenter = distance (offsetFrom item.marker.center point)
    toMarker = toCenter - item.marker.halfWidth
    toLabel = rectangleGap item.label { center: point, halfWidth: 0.0, halfHeight: 0.0 }
  Pixels $ max 0.0 (min toMarker toLabel)

selectTarget :: Drag -> Array Located -> Maybe { held :: Located, target :: Located }
selectTarget drag items = do
  held <- Array.find (\item -> item.node == drag.held) items
  let
    mobile = drag.viewport == Mobile
    connectionRange = if mobile then Pixels 52.0 else Pixels 70.0
    minimumTravel = if mobile then Pixels 24.0 else Pixels 34.0
    directHit = Pixels 3.0
    pointerBonus = 5.0
    markerPenalty = 6.0
    minimumIndirectScore = 4.0
    available item = Array.elem item.node drag.availableParents
    blocksPointer item
      | item.node == drag.held || available item = false
      | otherwise = distanceTo item drag.pointer == Pixels 0.0
    blocked = Array.any blocksPointer items
    candidate item
      | not (available item) = Nothing
      | otherwise = do
        let
          pointer@(Pixels pointerGap) = distanceTo item drag.pointer
          marker@(Pixels markerGap) = distanceTo item held.marker.center
          carePenalty = if item.node == Care then 10.0 else 0.0
          -- Keep the current target through small reversals, but prefer a direct hit
          retentionBonus = if Just item.node == drag.previous then 10.0 else 0.0
          proximity = min pointerGap (markerGap + markerPenalty) - retentionBonus
          score
            | pointer < directHit = Just (pointerGap - pointerBonus)
            | blocked = Nothing
            | marker < directHit = Just markerGap
            | drag.travel < minimumTravel = Nothing
            | Pixels proximity > connectionRange = Nothing
            | otherwise = Just (max minimumIndirectScore proximity + carePenalty)
        score <#> \value -> { item, score: value }
  best <- minimumBy (comparing _.score) (Array.mapMaybe candidate items)
  pure { held, target: best.item }

attractionRadius :: Distance
attractionRadius = Pixels 82.0

-- A small pull near the perimeter, fading back to zero under the pointer
attract :: { target :: Position, marker :: Position } -> Position
attract { target, marker } = do
  let
    Pixels radius = attractionRadius
    maximumGain = 0.45
    vector = offsetFrom marker target
    Pixels separation = distance vector
    t = clamp 0.0 1.0 (separation / radius)
    gain = maximumGain * (1.0 - t) * (1.0 - t)
  translate marker (scale gain vector)
