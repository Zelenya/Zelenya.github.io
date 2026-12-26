module Physics.Spacing
  ( Rectangle
  , axisGap
  , rectangleGap
  , Measured
  , Placement
  , Located
  , locate
  , ConnectionPreview
  , placeTargetLabel
  , highlight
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
  , NodeBounds
  , placements
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, minimumBy)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, sqrt)
import Data.Time.Duration (Milliseconds)
import Data.Traversable (mapAccumR)
import Graph.Geometry
  (Distance(..), Offset(..), Position(..), addOffsets, distance, offsetFrom, translate, zeroOffset)
import Graph.Layout (Viewport(..))
import Graph.Model (ConnectionKind(..), Node)
import Physics.Motion (Relation(..), isDescendant)
import Physics.Ripple as Ripple

type Rectangle = { center :: Position, halfWidth :: Number, halfHeight :: Number }

labelPadding :: Number
labelPadding = 1.0

type NodeBounds =
  { marker :: Position, radius :: Number, label :: Rectangle, footprint :: Rectangle }

type Measured = { node :: Node, bounds :: NodeBounds }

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

type ConnectionFade = { start :: Distance, range :: Distance }

connectionFade :: Viewport -> ConnectionFade
connectionFade = case _ of
  Desktop -> { start: Pixels 240.0, range: Pixels 78.0 }
  Mobile -> { start: Pixels 165.0, range: Pixels 54.0 }

connectionOpacity ::
  Viewport -> { kind :: ConnectionKind, restLength :: Distance } -> Distance -> Number
connectionOpacity viewport { kind, restLength: Pixels rest } =
  let
    { start: Pixels start, range: Pixels range } = connectionFade viewport
    careSlack = 4.0
    minimumSlack = 32.0
    slack = case kind of
      CareConnection -> careSlack
      BranchConnection -> max minimumSlack (start - rest)
    smoothstep t = t * t * (3.0 - 2.0 * t)
  in
    \(Pixels current) -> 1.0 - smoothstep (clamp 0.0 1.0 ((current - rest - slack) / range))

type Placement =
  { node :: Node
  , nodeOffset :: Offset
  , ring :: Maybe Ripple.Ring
  , labelOffset :: Offset
  , layer :: Int
  , visibility :: Visibility
  }

type Area r = { width :: Number, height :: Number, gutter :: Number | r }

data LabelDirection = Straight | TowardStart | TowardEnd

type LabelAdjustment = { offset :: Offset, direction :: LabelDirection }

noAdjustment :: LabelAdjustment
noAdjustment = { offset: zeroOffset, direction: Straight }

type LabelAxis =
  { marker :: Number, label :: Number, low :: Number, high :: Number, clearance :: Number }

labelAxes ::
  forall r.
  Area r ->
  NodeBounds ->
  Offset ->
  { slideAxis :: LabelAxis, inwardAxis :: LabelAxis, slideHorizontally :: Boolean }
labelAxes area home movement =
  let
    Position dot = translate home.marker movement
    Position text = translate home.label.center movement
    margin = 5.0
    axis marker label half size gutter =
      let
        low = half + margin - gutter
      in
        { marker, label, low, high: size - low, clearance: home.radius + half + margin }
    x = axis dot.x text.x home.label.halfWidth area.width area.gutter
    y = axis dot.y text.y home.label.halfHeight area.height 0.0
  in
    if abs (text.y - dot.y) > home.radius + home.label.halfHeight
    then { slideAxis: x, inwardAxis: y, slideHorizontally: true }
    else { slideAxis: y, inwardAxis: x, slideHorizontally: false }

-- Remember the side chosen on approach so reversing by a pixel cannot flip the text
fitLabel :: forall r. Area r -> NodeBounds -> LabelAdjustment -> Offset -> LabelAdjustment
fitLabel area home previous movement
  | movement == zeroOffset = noAdjustment
  | otherwise =
    let
      { slideAxis, inwardAxis, slideHorizontally } = labelAxes area home movement
      Pixels moved = distance movement
      room = min (inwardAxis.label - inwardAxis.low) (inwardAxis.high - inwardAxis.label)
      approach = 24.0
      amount = clamp 0.0 1.0 (min moved (approach - room) / approach)
      moreSpaceBefore a = a.marker - a.low > a.high - a.marker
      direction
        | amount == 0.0 = Straight
        | otherwise = case previous.direction of
          Straight -> if moreSpaceBefore slideAxis then TowardStart else TowardEnd
          TowardStart -> TowardStart
          TowardEnd -> TowardEnd
      -- Slide along the edge first and turn inward only when running out of room
      sign = case direction of
        Straight -> 0.0
        TowardStart -> -1.0
        TowardEnd -> 1.0
      space =
        if sign < 0.0 then slideAxis.marker - slideAxis.low else slideAxis.high - slideAxis.marker
      cornerProgress = clamp 0.0 1.0 (2.0 - space / slideAxis.clearance)
      inward = if moreSpaceBefore inwardAxis then -inwardAxis.clearance else inwardAxis.clearance
      adjust a fraction goal = clamp a.low a.high (a.label + fraction * (goal - a.label)) - a.label
      slide = adjust slideAxis amount (slideAxis.marker + sign * slideAxis.clearance)
      inwardShift = adjust inwardAxis (amount * cornerProgress) (inwardAxis.marker + inward)
      offset =
        if slideHorizontally
        then Offset { x: slide, y: inwardShift }
        else Offset { x: inwardShift, y: slide }
    in
      { offset, direction }

type Body r =
  { node :: Node
  , labelAdjustment :: LabelAdjustment
  , wave :: Ripple.Wave
  , labelShift :: Offset
  , home :: NodeBounds
  , nodeOffset :: Offset
  , relation :: Relation
  | r
  }

-- Negative gaps mean the rectangles overlap on that axis
axisGaps :: Rectangle -> Rectangle -> { x :: Number, y :: Number }
axisGaps a b =
  let
    Offset { x, y } = offsetFrom a.center b.center
  in
    { x: abs x - a.halfWidth - b.halfWidth, y: abs y - a.halfHeight - b.halfHeight }

-- Branch placement needs the full clearance on at least one axis
axisGap :: Rectangle -> Rectangle -> Number
axisGap a b =
  let
    { x, y } = axisGaps a b
  in
    if x > y then x else y

-- Fading and hit testing also account for the diagonal distance between corners
rectangleGap :: Rectangle -> Rectangle -> Number
rectangleGap a b =
  let
    { x, y } = axisGaps a b
  in
    if x > 0.0 && y > 0.0 then sqrt (x * x + y * y) else max x y

-- Resolve occlusion front to back, then return placements in measurement order
-- The stable layer sort breaks ties in DOM paint order
placements :: forall r. Milliseconds -> Array (Body r) -> Array Placement
placements now bodies = map _.placement $ Array.sortBy (comparing _.index) placed
  where
  indexed = Array.mapWithIndex (\index body -> { index, body, layer: layer body }) bodies
  placed = (mapAccumR place [] (Array.sortBy (comparing _.layer) indexed)).value
  layer body = case body.relation of
    Held -> 4
    Descendant _ -> 2
    Parent -> 1
    Independent -> if body.nodeOffset == zeroOffset then 0 else 1
  place foreground { index, body, layer: paintLayer } =
    let
      { home, nodeOffset } = body
      text = home.label { center = translate home.label.center nodeOffset }
      extent = home.radius + 2.0
      marker = { center: translate home.marker nodeOffset, halfWidth: extent, halfHeight: extent }
      labelOffset = addOffsets body.labelAdjustment.offset body.labelShift
      label = text { center = translate text.center labelOffset }
      maxFadeRadius = 12.0
      fullFadeTravel = 32.0
      overlapTolerance = 7.0
      dimmest = 0.2
      fade level other =
        let
          nearest = min (rectangleGap marker other.box) (rectangleGap label other.box)
          fraction = clamp 0.0 1.0 (nearest / other.fadeRadius)
        in
          min level (dimmest + (1.0 - dimmest) * fraction)
      visibility
        | not (isDescendant body.relation) = NoDelay $ foldl fade 1.0 foreground
        | Array.any (\other -> rectangleGap label other.box < -overlapTolerance) foreground =
          Crowded
        | otherwise = NoDelay 1.0
      Pixels travel = distance nodeOffset
      fadeRadius = clamp 0.1 maxFadeRadius (travel * maxFadeRadius / fullFadeTravel)
      add box = Array.cons { box, fadeRadius }
      visible
        | nodeOffset == zeroOffset = foreground
        | isCovered visibility = add marker foreground
        | otherwise = add marker (add label foreground)
    in
      { accum: visible
      , value:
          { index
          , placement:
              { node: body.node
              , nodeOffset
              , labelOffset
              , layer: paintLayer
              , visibility
              , ring: Ripple.ring now body.wave
              }
          }
      }

type Located =
  { node :: Node
  , marker :: Rectangle
  , label :: Rectangle
  , labelOrigin :: Position
  , visible :: Boolean
  }

locate :: Array Measured -> Array Placement -> Array Located
locate = Array.zipWith \{ node, bounds } pose ->
  let
    center = translate bounds.marker pose.nodeOffset
    labelOrigin = translate bounds.label.center pose.nodeOffset
  in
    { node
    , labelOrigin
    , marker: { center, halfWidth: bounds.radius, halfHeight: bounds.radius }
    , label: bounds.label { center = translate labelOrigin pose.labelOffset }
    , visible: not (isCovered pose.visibility)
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
placeTargetLabel area items previous { held, target } =
  let
    Position marker = target.marker.center
    Position heldCenter = held.label.center
    { halfWidth, halfHeight } = target.label
    edgeMargin = 6.0
    ringClearance = 17.0
    labelGap = 8.0
    clearance = Pixels 5.0
    fallbackClearance = Pixels 3.0
    radius = target.marker.halfWidth + ringClearance
    inset half size = clamp (half + edgeMargin) (size - half - edgeMargin)
    at x y =
      target.label
        { center = Position { x: inset halfWidth area.width x, y: inset halfHeight area.height y } }
    -- A multi-line title can cover the whole ring and both nearby slots
    beside = held.label.halfWidth + halfWidth + labelGap
    beyond = held.label.halfHeight + halfHeight + labelGap
    above x = at x (marker.y - radius - halfHeight)
    below x = at x (marker.y + radius + halfHeight)
    candidates =
      [ target.label
      , above marker.x
      , below marker.x
      , at (marker.x - radius - halfWidth) marker.y
      , at (marker.x + radius + halfWidth) marker.y
      , at (heldCenter.x - beside) marker.y
      , at (heldCenter.x + beside) marker.y
      , at marker.x (heldCenter.y - beyond)
      , at marker.x (heldCenter.y + beyond)
      , above (marker.x - halfWidth)
      , above (marker.x + halfWidth)
      , below (marker.x - halfWidth)
      , below (marker.x + halfWidth)
      ]
    clear gap box item = rectangleGap box item.label > gap && rectangleGap box item.marker > gap
    fits (Pixels gap) box = clear gap box held && rectangleGap box target.marker > gap
    open gap@(Pixels padding) box = fits gap box
      && Array.all (\item -> item.node == target.node || not item.visible || clear padding box item)
           items
    -- Give the current spot a little slack while a ripple passes
    choose old =
      let
        center@(Position point) = translate target.labelOrigin old.labelOffset
        box = at point.x point.y
      in
        if open (Pixels 0.0) box
        then Just box
        else minimumBy (comparing (distance <<< offsetFrom center <<< _.center))
          $ Array.filter (open clearance) candidates
    chosen = case previous of
      Just old
        | old.node == target.node -> choose old
      Just _ -> Array.find (open clearance) candidates
      Nothing -> Array.find (open clearance) candidates
    spot = case chosen of
      Just box -> box
      Nothing -> fromMaybe target.label $ Array.find (fits fallbackClearance) candidates
  in
    { node: target.node, labelOffset: offsetFrom target.labelOrigin spot.center }

highlight :: ConnectionPreview -> Array Placement -> Array Placement
highlight target = map \pose ->
  if pose.node /= target.node
  then pose
  else pose { labelOffset = target.labelOffset, visibility = NoDelay 1.0, layer = 3 }
