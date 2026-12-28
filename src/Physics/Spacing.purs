module Physics.Spacing
  ( Body
  , Placement
  , Located
  , Visibility(..)
  , opacity
  , isCovered
  , connectionVisibility
  , connectionOpacity
  , LabelDirection
  , LabelAdjustment
  , noAdjustment
  , fitLabel
  , labelPadding
  , placements
  , confineLabel
  , retargetLabelShift
  , settlingLabelOffset
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Number (abs)
import Data.Time.Duration (Milliseconds)
import Data.Traversable (mapAccumR)
import Graph.Geometry (Distance(..), NodeBounds, Offset(..), Position(..), Rectangle)
import Graph.Geometry as Geometry
import Graph.Layout (Viewport(..))
import Graph.Model (Node)
import Hylograph.Forces.Contain as Contain
import Hylograph.Transition.Tick (easeOutQuad, lerp, lerpClamped)
import Physics.Motion (Relation(..), following, smoothstep)
import Physics.Ripple as Ripple

labelPadding :: Number
labelPadding = 1.0

data Visibility = NoDelay Number | Crowded
  derive (Eq)

opacity :: Visibility -> Number
opacity = case _ of
  NoDelay level -> level
  Crowded -> 0.4

isCovered :: Visibility -> Boolean
isCovered visibility = opacity visibility < 0.5

connectionVisibility :: Visibility -> Visibility -> Visibility
connectionVisibility parent child = if opacity parent < opacity child then parent else child

connectionOpacity :: Viewport -> Boolean -> Distance -> Distance -> Number
connectionOpacity viewport fromCare (Pixels rest) = fade
  where
  start = if viewport == Mobile then 165.0 else 240.0
  range = if viewport == Mobile then 54.0 else 78.0
  slack = if fromCare then 4.0 else max 32.0 (start - rest)
  fade (Pixels current) = 1.0 - smoothstep (clamp 0.0 1.0 ((current - rest - slack) / range))

type Placement =
  { nodeOffset :: Offset
  , ring :: Maybe Ripple.Ring
  , labelOffset :: Offset
  , layer :: Int
  , visibility :: Visibility
  }

type Area r = { width :: Number, height :: Number, gutter :: Number | r }

data LabelDirection = Straight | TowardStart | TowardEnd
  derive (Eq)

type LabelAdjustment = { offset :: Offset, direction :: LabelDirection }

noAdjustment :: LabelAdjustment
noAdjustment = { offset: Geometry.zeroOffset, direction: Straight }

-- Keep the label on the same side through small reversals
fitLabel :: forall r. Area r -> NodeBounds -> LabelAdjustment -> Offset -> LabelAdjustment
fitLabel area home previous movement
  | movement == Geometry.zeroOffset = noAdjustment
  | otherwise = do
    let
      Position dot = Geometry.translate home.marker movement
      Position text = Geometry.translate home.label.center movement
      margin = 5.0
      axis marker label half size gutter =
        { marker, label, low, high: size - low, clearance: home.radius + half + margin }
        where
        low = half + margin - gutter
      x = axis dot.x text.x home.label.halfWidth area.width area.gutter
      y = axis dot.y text.y home.label.halfHeight area.height 0.0
      slideHorizontally = abs (text.y - dot.y) > home.radius + home.label.halfHeight
      slideAxis = if slideHorizontally then x else y
      inwardAxis = if slideHorizontally then y else x
      Pixels moved = Geometry.distance movement
      room = min (inwardAxis.label - inwardAxis.low) (inwardAxis.high - inwardAxis.label)
      approach = 24.0
      amount = clamp 0.0 1.0 (min moved (approach - room) / approach)
      moreSpaceBefore a = a.marker - a.low > a.high - a.marker
      direction
        | amount == 0.0 = Straight
        | previous.direction /= Straight = previous.direction
        | moreSpaceBefore slideAxis = TowardStart
        | otherwise = TowardEnd
      -- Slide along the edge before turning inward at a corner
      sign = case direction of
        Straight -> 0.0
        TowardStart -> -1.0
        TowardEnd -> 1.0
      space =
        if sign < 0.0 then slideAxis.marker - slideAxis.low else slideAxis.high - slideAxis.marker
      cornerProgress = clamp 0.0 1.0 (2.0 - space / slideAxis.clearance)
      inward = if moreSpaceBefore inwardAxis then -inwardAxis.clearance else inwardAxis.clearance
      adjust a fraction goal = clamp a.low a.high (lerp a.label goal fraction) - a.label
      slide = adjust slideAxis amount (slideAxis.marker + sign * slideAxis.clearance)
      inwardShift = adjust inwardAxis (amount * cornerProgress) (inwardAxis.marker + inward)
      offset = if slideHorizontally then pair slide inwardShift else pair inwardShift slide
      pair a b = Offset { x: a, y: b }
    { offset, direction }

type Body r =
  { index :: Int
  , node :: Node
  , labelAdjustment :: LabelAdjustment
  , wave :: Ripple.Wave
  , labelShift :: Offset
  , home :: NodeBounds
  , nodeOffset :: Offset
  , relation :: Relation
  | r
  }

-- A stable sort preserves DOM paint order within each layer
placements :: forall r. Milliseconds -> Array (Body r) -> Array Located
placements now bodies = map _.item $ Array.sortWith _.index placed
  where
  placed = (mapAccumR place [] (Array.sortWith layer bodies)).value
  layer body = case body.relation of
    Held -> 4
    Descendant _ _ -> 2
    Parent -> 1
    Independent -> if body.nodeOffset == Geometry.zeroOffset then 0 else 1
  place foreground body@{ index, home, nodeOffset } = do
    let
      labelOrigin = Geometry.translate home.label.center nodeOffset
      center = Geometry.translate home.marker nodeOffset
      marker = Geometry.square center (home.radius + 2.0)
      labelOffset = Geometry.addOffsets body.labelAdjustment.offset body.labelShift
      label = home.label { center = Geometry.translate labelOrigin labelOffset }
      fade level { box, fadeRadius: reach } = min level (lerpClamped 0.2 1.0 (nearest / reach))
        where
        nearest = min (Geometry.rectangleGap marker box) (Geometry.rectangleGap label box)
      crowded other = Geometry.rectangleGap label other.box < -7.0
      visibility
        | following body.relation == Nothing = NoDelay $ foldl fade 1.0 foreground
        | Array.any crowded foreground = Crowded
        | otherwise = NoDelay 1.0
      Pixels travel = Geometry.distance nodeOffset
      fadeRadius = clamp 0.1 12.0 (travel * 12.0 / 32.0)
      add box = Array.cons { box, fadeRadius }
      visible
        | nodeOffset == Geometry.zeroOffset = foreground
        | isCovered visibility = add marker foreground
        | otherwise = add marker (add label foreground)
      pose =
        { nodeOffset, labelOffset, layer: layer body, visibility, ring: Ripple.ring now body.wave }
      item = { node: body.node, marker: center, radius: home.radius, labelOrigin, label, pose }
    { accum: visible, value: { index, item } }

-- Hit testing uses the actual marker radius, without the extra clearance used for fading.
type Located =
  { node :: Node
  , marker :: Position
  , radius :: Number
  , label :: Rectangle
  , labelOrigin :: Position
  , pose :: Placement
  }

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

retargetLabelShift :: forall r. Body r -> Body r -> Offset
retargetLabelShift previous destination = Geometry.offsetFrom (labelCenter destination)
  (Geometry.translate (labelCenter previous) previous.labelShift)

-- When a new connection swaps the label's side, take it around its own dot
settlingLabelOffset :: forall a r. Area a -> Body r -> Number -> Offset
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
