module Physics.Labels (confineLabel, retargetLabelShift, settlingLabelOffset) where

import Prelude

import Data.Number (abs)
import Graph.Geometry
  ( Distance(..)
  , NodeBounds
  , Offset(..)
  , Position(..)
  , addOffsets
  , distance
  , offsetFrom
  , scale
  , translate
  , zeroOffset
  )
import Hylograph.Forces.Contain as Contain
import Physics.Spacing (LabelAdjustment, labelPadding)

type LabelState r =
  { home :: NodeBounds
  , nodeOffset :: Offset
  , labelAdjustment :: LabelAdjustment
  , labelShift :: Offset
  | r
  }

labelCenter :: forall r. LabelState r -> Position
labelCenter body =
  translate (translate body.home.label.center body.nodeOffset) body.labelAdjustment.offset

confineLabel :: forall r. Contain.Region -> LabelState r -> Offset -> Offset
confineLabel region body shift@(Offset delta)
  | shift == zeroOffset = zeroOffset
  | otherwise =
    let
      { halfWidth, halfHeight } = body.home.label
      Position center = labelCenter body
      allowed = Contain.project region 0.0 (halfWidth - labelPadding) (halfHeight - labelPadding)
        (center.x + delta.x) (center.y + delta.y)
      limit amount = clamp (min 0.0 amount) (max 0.0 amount)
    in
      Offset { x: limit delta.x (allowed.x - center.x), y: limit delta.y (allowed.y - center.y) }

retargetLabelShift ::
  forall r s. { previous :: LabelState r, destination :: LabelState s } -> Offset
retargetLabelShift { previous, destination } =
  let
    previousLabelCenter = translate (translate previous.home.label.center previous.nodeOffset)
      (addOffsets previous.labelAdjustment.offset previous.labelShift)
    destinationLabelCenter = labelCenter destination
  in
    offsetFrom destinationLabelCenter previousLabelCenter

-- When a new connection swaps the label's side, take it around its own dot
settlingLabelOffset ::
  forall a r. { width :: Number, height :: Number | a } -> LabelState r -> Number -> Offset
settlingLabelOffset environment body factor
  | distance body.labelShift < Pixels body.home.radius = scale factor body.labelShift
  | otherwise = addOffsets (scale factor body.labelShift) labelArc
    where
    { marker: center, radius, label } = body.home
    Position dot = center
    end@(Offset to) = offsetFrom center label.center
    start@(Offset from) = addOffsets end (addOffsets body.labelAdjustment.offset body.labelShift)
    vertical point = abs point.y > label.halfHeight + radius
    -- Continue on the label's side when it starts off-center
    around bias coord size half =
      let
        clearance = half + radius + 6.0
        positive = if abs bias > radius then bias > 0.0 else coord < size / 2.0
      in
        if positive then clearance else -clearance
    t = factor * (1.0 - factor)
    arc = min 1.0 (6.0 * t)
    bend = scale (arc * (2.0 - arc))
    labelArc
      | vertical from /= vertical to = scale (2.0 * t) (addOffsets start end)
      | vertical from && from.y * to.y < 0.0 =
        bend $ Offset { x: around (from.x + to.x) dot.x environment.width label.halfWidth, y: 0.0 }
      | not (vertical from) && from.x * to.x < 0.0 = bend
        $ Offset { x: 0.0, y: around (from.y + to.y) dot.y environment.height label.halfHeight }
      | otherwise = zeroOffset
