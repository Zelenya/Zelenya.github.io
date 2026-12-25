module Physics.Spacing
  ( Rectangle
  , Placement
  , Visibility(..)
  , opacity
  , isCovered
  , connectionVisibility
  , connectionOpacity
  , LabelDirection
  , LabelAdjustment
  , noAdjustment
  , fitLabel
  , NodeBounds
  , placements
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Number (abs, sqrt)
import Data.Traversable (mapAccumR)
import Graph.Geometry
  (Distance(..), Offset(..), Position(..), distance, offsetFrom, translate, zeroOffset)
import Graph.Layout (Viewport(..))
import Graph.Model (ConnectionKind(..), Node)
import Physics.Motion (Relation(..), isDescendant)

type Rectangle = { center :: Position, halfWidth :: Number, halfHeight :: Number }

type NodeBounds =
  { marker :: Position
  , radius :: Number
  , label :: Rectangle
  , footprint :: Rectangle
  }

data Visibility = NoDelay Number | Crowded

opacity :: Visibility -> Number
opacity = case _ of
  NoDelay level -> level
  Crowded -> 0.4

isCovered :: Visibility -> Boolean
isCovered visibility = opacity visibility < 0.5

connectionVisibility :: Visibility -> Visibility -> Visibility
connectionVisibility parent child =
  if opacity parent < opacity child then parent else child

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

labelAxes
  :: forall r
   . Area r
  -> NodeBounds
  -> Offset
  -> { slideAxis :: LabelAxis, inwardAxis :: LabelAxis, slideHorizontally :: Boolean }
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
        if sign < 0.0
        then slideAxis.marker - slideAxis.low
        else slideAxis.high - slideAxis.marker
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
  , home :: NodeBounds
  , nodeOffset :: Offset
  , relation :: Relation
  | r
  }

-- Negative gaps measure how far the nearer edge has crossed into the other box
rectangleGap :: Rectangle -> Rectangle -> Number
rectangleGap a b =
  let
    Offset { x, y } = offsetFrom a.center b.center
    dx = abs x - a.halfWidth - b.halfWidth
    dy = abs y - a.halfHeight - b.halfHeight
  in
    if dx > 0.0 && dy > 0.0 then sqrt (dx * dx + dy * dy) else max dx dy

-- Paint order breaks ties within a layer, just as it does in the DOM
placements :: forall r. Array (Body r) -> Array Placement
placements bodies = (mapAccumR place [] (Array.sortBy (comparing layer) bodies)).value
  where
  layer body = case body.relation of
    Held -> 3
    Descendant _ -> 2
    Parent -> 1
    Independent -> if body.nodeOffset == zeroOffset then 0 else 1
  place foreground body@{ home, nodeOffset } =
    let
      text = home.label { center = translate home.label.center nodeOffset }
      extent = home.radius + 2.0
      marker = { center: translate home.marker nodeOffset, halfWidth: extent, halfHeight: extent }
      labelOffset = body.labelAdjustment.offset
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
        | Array.any (\other -> rectangleGap label other.box < -overlapTolerance) foreground = Crowded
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
      , value: { node: body.node, nodeOffset, labelOffset, layer: layer body, visibility }
      }
