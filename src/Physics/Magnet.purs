module Physics.Magnet (Branch, Preview, selectTarget, attract, highlight, destinationLayer) where

import Prelude

import Control.Alternative (guard, (<|>))
import Data.Array as Array
import Data.Foldable (minimumBy)
import Data.Maybe (Maybe(..), fromMaybe)
import Graph.Geometry (Distance(..), Position(..), Offset, square, distanceBetween, rectangleGap)
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Viewport(..))
import Graph.Model (findNode, Node(..))
import Hylograph.Forces.Contain as Contain
import Hylograph.Transition.Interpolate (lerpPoint)
import Hylograph.Transition.Tick (easeInQuad)
import Physics.Spacing (Located, Placement, Visibility(..), isCovered)

type Preview = { node :: Node, labelOffset :: Offset }

type Branch = { node :: Node, availableParents :: Array Node }

-- Touching either the label or the marker counts as a hit
distanceTo :: Located -> Position -> Distance
distanceTo item point = Pixels $ max 0.0 (min (radius - item.radius) gap)
  where
  Pixels radius = distanceBetween item.marker point
  gap = rectangleGap item.label (square point 0.0)

selectTarget ::
  Canvas -> Branch -> Maybe Preview -> Position -> Distance -> Array Located -> Maybe Preview
selectTarget area drag previous point travel items = do
  guard (not (Array.null drag.availableParents))
  held <- findNode items drag.node
  let
    mobile = area.viewport == Mobile
    connectionRange = if mobile then Pixels 52.0 else Pixels 70.0
    minimumTravel = if mobile then Pixels 24.0 else Pixels 34.0
    directHit = Pixels 3.0
    available item = Array.elem item.node drag.availableParents
    blocksPointer item =
      item.node /= drag.node && not (available item) && distanceTo item point == Pixels 0.0
    blocked = Array.any blocksPointer items
    candidate item = score
      where
      pointer@(Pixels gap) = distanceTo item point
      marker@(Pixels offset) = distanceTo item held.marker
      carePenalty = if item.node == Care then 10.0 else 0.0
      retentionBonus = if Just item.node == map _.node previous then 10.0 else 0.0
      proximity = min gap (offset + 6.0) - retentionBonus
      ranked value = Just { item, score: value }
      -- A direct hit wins even when the current target has a retention bonus.
      score
        | pointer < directHit = ranked (gap - 5.0)
        | blocked = Nothing
        | marker < directHit = ranked offset
        | travel < minimumTravel || Pixels proximity > connectionRange = Nothing
        | otherwise = ranked (max 4.0 proximity + carePenalty)
  best <- minimumBy (comparing _.score) (Array.mapMaybe candidate (Array.filter available items))
  pure $ placeTargetLabel held best.item
  where
  -- Move just the destination name when the held label would hide it
  placeTargetLabel held target =
    { node: target.node, labelOffset: Geometry.offsetFrom target.labelOrigin spot.center }
    where
    Position marker = target.marker
    Position heldCenter = held.label.center
    { halfWidth, halfHeight } = target.label
    labelGap = 8.0
    radius = target.radius + 17.0
    canvas = Contain.rectangle 0.0 0.0 area.width area.height
    project = Contain.project canvas 6.0 halfWidth halfHeight
    at x y = target.label { center = Position (project x y) }
    -- A multi-line title can cover the whole ring and both nearby slots
    beside = held.label.halfWidth + halfWidth + labelGap
    beyond = held.label.halfHeight + halfHeight + labelGap
    above x = at x (marker.y - radius - halfHeight)
    below x = at x (marker.y + radius + halfHeight)
    besideMarker x = at (marker.x + x) marker.y
    pair f d = [ f (-d), f d ]
    candidates = [ target.label, above marker.x, below marker.x ]
      <> pair besideMarker (radius + halfWidth)
      <> pair (\x -> at (heldCenter.x + x) marker.y) beside
      <> pair (\y -> at marker.x (heldCenter.y + y)) beyond
      <> pair (\x -> above (marker.x + x)) halfWidth
      <> pair (\x -> below (marker.x + x)) halfWidth
    dot item = square item.marker item.radius
    clear gap box item = rectangleGap box item.label > gap && rectangleGap box (dot item) > gap
    fits gap box = clear gap box held && rectangleGap box (dot target) > gap
    visible item =
      Array.notElem item.node [ target.node, held.node ] && not (isCovered item.pose.visibility)
    obstacles = Array.filter visible items
    open gap box = fits gap box && Array.all (clear gap box) obstacles
    -- Give the current spot a little slack while a ripple passes.
    chosen = case previous of
      Just old
        | old.node == target.node ->
          if open 0.0 box
          then Just box
          else minimumBy (comparing proximity) (Array.filter (open 5.0) candidates)
          where
          center@(Position p) = Geometry.translate target.labelOrigin old.labelOffset
          box = at p.x p.y
          proximity = distanceBetween center <<< _.center
      _ -> Array.find (open 5.0) candidates
    spot = fromMaybe target.label $ chosen <|> Array.find (fits 3.0) candidates

-- A small pull near the perimeter, fading back to zero under the pointer
attract :: Position -> Position -> Position
attract marker@(Position start) target@(Position goal) = Position (lerpPoint start goal gain)
  where
  Pixels gap = distanceBetween marker target
  gain = 0.45 * easeInQuad (1.0 - min 1.0 (gap / 82.0))

destinationLayer :: Int
destinationLayer = 3

highlight :: Preview -> Located -> Placement
highlight target { node, pose } =
  if node /= target.node
  then pose
  else pose { labelOffset = target.labelOffset, visibility = NoDelay 1.0, layer = destinationLayer }
