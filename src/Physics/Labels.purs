module Physics.Labels (confineLabel, retargetLabelShift, settlingLabelOffset) where

import Prelude

import Data.Number (abs)
import Graph.Geometry (Distance(..), Offset(..), Position(..))
import Graph.Geometry as Geometry
import Hylograph.Forces.Contain as Contain
import Hylograph.Transition.Tick (easeOutQuad)
import Physics.Spacing (Body, labelPadding)

labelCenter :: forall r. Body r -> Position
labelCenter body = Geometry.translate (Geometry.translate body.home.label.center body.nodeOffset)
  body.labelAdjustment.offset

confineLabel :: forall r. Contain.Region -> Body r -> Offset -> Offset
confineLabel region body shift@(Offset delta)
  | shift == Geometry.zeroOffset = Geometry.zeroOffset
  | otherwise = do
    let
      { halfWidth, halfHeight } = body.home.label
      Position center = labelCenter body
      allowed = Contain.project region 0.0 (halfWidth - labelPadding) (halfHeight - labelPadding)
        (center.x + delta.x) (center.y + delta.y)
      limit amount = clamp (min 0.0 amount) (max 0.0 amount)
    Offset { x: limit delta.x (allowed.x - center.x), y: limit delta.y (allowed.y - center.y) }

retargetLabelShift :: forall r s. { previous :: Body r, destination :: Body s } -> Offset
retargetLabelShift { previous, destination } = Geometry.offsetFrom (labelCenter destination)
  (Geometry.translate (labelCenter previous) previous.labelShift)

-- When a new connection swaps the label's side, take it around its own dot
settlingLabelOffset ::
  forall a r. { width :: Number, height :: Number | a } -> Body r -> Number -> Offset
settlingLabelOffset environment body factor
  | Geometry.distance body.labelShift < Pixels body.home.radius =
    Geometry.scale factor body.labelShift
  | otherwise = Geometry.addOffsets (Geometry.scale factor body.labelShift) labelArc
    where
    { marker: center, radius, label } = body.home
    Position dot = center
    end@(Offset to) = Geometry.offsetFrom center label.center
    start@(Offset from) =
      Geometry.addOffsets end (Geometry.addOffsets body.labelAdjustment.offset body.labelShift)
    vertical point = abs point.y > label.halfHeight + radius
    -- Continue on the label's side when it starts off-center
    around bias coord size half = do
      let
        clearance = half + radius + 6.0
        positive = if abs bias > radius then bias > 0.0 else coord < size / 2.0
      if positive then clearance else -clearance
    t = factor * (1.0 - factor)
    bend = Geometry.scale (easeOutQuad (min 1.0 (6.0 * t)))
    labelArc
      | vertical from /= vertical to = Geometry.scale (2.0 * t) (Geometry.addOffsets start end)
      | vertical from && from.y * to.y < 0.0 =
        bend $ Offset { x: around (from.x + to.x) dot.x environment.width label.halfWidth, y: 0.0 }
      | not (vertical from) && from.x * to.x < 0.0 = bend
        $ Offset { x: 0.0, y: around (from.y + to.y) dot.y environment.height label.halfHeight }
      | otherwise = Geometry.zeroOffset
