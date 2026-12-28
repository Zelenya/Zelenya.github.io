module Physics.Spacing
  ( Body
  , Placement
  , Located
  , ConnectionPreview
  , placeTargetLabel
  , highlight
  , destinationLayer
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
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimumBy)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs)
import Data.Time.Duration (Milliseconds)
import Data.Traversable (mapAccumR)
import Graph.Geometry (Distance(..), NodeBounds, Offset(..), Position(..), Rectangle)
import Graph.Geometry as Geometry
import Graph.Layout (Viewport(..))
import Graph.Model (Node)
import Hylograph.Forces.Contain as Contain
import Hylograph.Transition.Tick (lerp, lerpClamped)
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

connectionOpacity ::
  Viewport -> { fromCare :: Boolean, restLength :: Distance } -> Distance -> Number
connectionOpacity viewport { fromCare, restLength: Pixels rest } = do
  let
    { start, range } = case viewport of
      Desktop -> { start: 240.0, range: 78.0 }
      Mobile -> { start: 165.0, range: 54.0 }
    slack = if fromCare then 4.0 else max 32.0 (start - rest)
  \(Pixels current) -> 1.0 - smoothstep (clamp 0.0 1.0 ((current - rest - slack) / range))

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
      axis marker label half size gutter = do
        let
          low = half + margin - gutter
        { marker, label, low, high: size - low, clearance: home.radius + half + margin }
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
      offset =
        if slideHorizontally
        then Offset { x: slide, y: inwardShift }
        else Offset { x: inwardShift, y: slide }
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
      extent = home.radius + 2.0
      marker = { center, halfWidth: extent, halfHeight: extent }
      labelOffset = Geometry.addOffsets body.labelAdjustment.offset body.labelShift
      label = home.label { center = Geometry.translate labelOrigin labelOffset }
      maxFadeRadius = 12.0
      fullFadeTravel = 32.0
      overlapTolerance = 7.0
      dimmest = 0.2
      fade level other = do
        let
          nearest =
            min (Geometry.rectangleGap marker other.box) (Geometry.rectangleGap label other.box)
        min level (lerpClamped dimmest 1.0 (nearest / other.fadeRadius))
      visibility
        | following body.relation == Nothing = NoDelay $ foldl fade 1.0 foreground
        | Array.any (\other -> Geometry.rectangleGap label other.box < -overlapTolerance)
          foreground = Crowded
        | otherwise = NoDelay 1.0
      Pixels travel = Geometry.distance nodeOffset
      fadeRadius = clamp 0.1 maxFadeRadius (travel * maxFadeRadius / fullFadeTravel)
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

type ConnectionPreview = { node :: Node, labelOffset :: Offset }

-- Move just the destination name when the held label would hide it
placeTargetLabel ::
  forall r.
  Area r ->
  Array Located ->
  Maybe ConnectionPreview ->
  { held :: Located, target :: Located } ->
  ConnectionPreview
placeTargetLabel area items previous { held, target } = do
  let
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
    dot item = { center: item.marker, halfWidth: item.radius, halfHeight: item.radius }
    clear gap box item =
      Geometry.rectangleGap box item.label > gap && Geometry.rectangleGap box (dot item) > gap
    fits gap box = clear gap box held && Geometry.rectangleGap box (dot target) > gap
    visible item =
      Array.notElem item.node [ target.node, held.node ] && not (isCovered item.pose.visibility)
    obstacles = Array.filter visible items
    open gap box = fits gap box && Array.all (clear gap box) obstacles
    -- Give the current spot a little slack while a ripple passes.
    choose old =
      if open 0.0 box
      then Just box
      else minimumBy (comparing (Geometry.distanceBetween center <<< _.center))
        (Array.filter (open 5.0) candidates)
      where
      center@(Position point) = Geometry.translate target.labelOrigin old.labelOffset
      box = at point.x point.y
    chosen
      | Just old <- previous, old.node == target.node = choose old
      | otherwise = Array.find (open 5.0) candidates
    spot = case chosen of
      Just box -> box
      Nothing -> fromMaybe target.label (Array.find (fits 3.0) candidates)
  { node: target.node, labelOffset: Geometry.offsetFrom target.labelOrigin spot.center }

destinationLayer :: Int
destinationLayer = 3

highlight :: ConnectionPreview -> Located -> Placement
highlight target { node, pose } =
  if node /= target.node
  then pose
  else pose { labelOffset = target.labelOffset, visibility = NoDelay 1.0, layer = destinationLayer }
