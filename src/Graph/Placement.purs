module Graph.Placement (LayoutMode(..), LayoutIssue(..), LayoutResult, placeGraph, betterLayout) where

import Prelude

import Data.Array as Array
import Data.Foldable (any, foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number (abs, atan2, pi)
import Graph.Connections (Connections, parentOf)
import Graph.Geometry
  ( Distance(..), NodeBounds, Offset(..), Position(..), Radians(..), Rectangle, Segment
  , axisGap, crosses, distance, intersects, narrowAngle, nodeBounds, offsetFrom, scale, translate, unitVector
  )
import Graph.Layout (Canvas, LayoutRegion, Measured, Viewport(..), branchSize, inContactGroup, regionFor)
import Graph.Model (Kind(..), Node(..), describe)

markerBox :: Node -> NodeBounds -> Rectangle
markerBox node b =
  let
    -- Two markers plus the minimum gap must clear the 22px link hit area
    radius = if node == Care then b.radius + 14.0 else max 10.0 (b.radius + 3.0)
  in
    { center: b.marker, halfWidth: radius, halfHeight: radius }

fitsRegion :: LayoutRegion -> Rectangle -> Boolean
fitsRegion region { center: Position p, halfWidth, halfHeight } =
  let
    margin = if region.viewport == Mobile then 9.0 else min 28.0 (region.width * 0.016)
  in
    min p.x (region.width - p.x) >= halfWidth + margin
      && min (p.y - region.top) (region.bottom - p.y) >= halfHeight + margin

data LayoutMode = Fresh | Rebalance
  derive (Eq)

-- Start at the existing bearing so branches avoid a shared grid
candidateDirections :: Offset -> Array Offset
candidateDirections (Offset { x, y }) =
  let
    directionCount = 24
    initial = atan2 y x
    ray i = unitVector $ Radians $ initial + toNumber i * 2.0 * pi / toNumber directionCount
  in
    map ray (Array.range 0 (directionCount - 1))

-- Constructor order sets severity, then the issue count breaks ties
data LayoutIssue = Clear | Underfilled | Crossing | Obscured | NoRoom
  derive (Eq, Ord)

type PlacementState =
  { worst :: LayoutIssue, issues :: Int, placed :: Array Measured, lines :: Array Segment, boxes :: Array Rectangle }

type LayoutResult = { worst :: LayoutIssue, issues :: Int, layout :: Array Measured }

betterLayout :: LayoutResult -> LayoutResult -> LayoutResult
betterLayout a b =
  if (compare a.worst b.worst <> compare a.issues b.issues) == GT then b else a

type PlacementRules =
  { fromCare :: Boolean, mode :: LayoutMode, region :: LayoutRegion, spacing :: Number, clearance :: Number }

type Candidate = { marker :: Position, label :: Rectangle, issue :: LayoutIssue, cost :: Number }

labelOffsets :: Node -> NodeBounds -> { above :: Offset, all :: Array Offset }
labelOffsets node bounds =
  let
    labelGap = 10.0
    diagonalLabelShift = if node == Care then 1.0 else 0.65
    gap = bounds.radius + labelGap
    right = Offset { x: gap + bounds.label.halfWidth, y: 0.0 }
    above = Offset { x: 0.0, y: -(gap + bounds.label.halfHeight) }
    sides = [ above, scale (-1.0) above, scale (-1.0) right, right ]
    diagonals = [ -1.0, 1.0 ] >>= \x ->
      [ -1.0, 1.0 ] <#> \y -> Offset
        { x: x * diagonalLabelShift * bounds.label.halfWidth, y: y * (gap + bounds.label.halfHeight) }
  in
    { above, all: sides <> diagonals }

connectionLengthPenalty :: PlacementRules -> Array Position -> Number -> Number
connectionLengthPenalty { fromCare, spacing, region } children radius =
  let
    shortest = spacing * if fromCare then 0.75 else 0.52
    longest = spacing * if Array.null children && region.viewport == Desktop then 1.0 else 1.28
  in
    3.0 * abs (radius - clamp shortest longest radius)

placeNode :: PlacementRules -> PlacementState -> Array Position -> Maybe Position -> Measured -> Candidate
placeNode rules@{ mode, region, spacing, clearance } { boxes, lines } children parent { node, bounds } =
  let
    offsets = labelOffsets node bounds
    labelDrift offset = distance (offsetFrom bounds.label.center (translate bounds.marker offset))
    marker = markerBox node bounds
    obstacles = Array.filter (\box -> Just box.center /= parent) boxes
    preferred = clearance * 2.5
    clearanceAround box = foldl (\d other -> min d (axisGap box other)) preferred boxes
    -- Reuse the label's padding when rebalancing
    hits = intersects (if mode == Rebalance then 1.0 else 2.0)
    blocked box = Array.any (flip hits box) lines
    better best issue cost = issue < best.issue || issue == best.issue && cost < best.cost
    tryLabel point edge markerIssue baseline best offset
      | not (better best markerIssue baseline) = best
      | otherwise =
          let
            label = bounds.label { center = translate point offset }
            room = clearanceAround label
            hidesChild end = hits { start: point, end } label
          in
            if room < clearance || not (fitsRegion region label) || any (flip hits label) edge then best
            else
              let
                issue = if blocked label then Obscured else markerIssue
                cost
                  | Array.any hidesChild children = baseline + spacing
                  | mode == Rebalance =
                      let
                        Pixels movement = labelDrift offset
                      in
                        baseline + min spacing movement
                  | otherwise = baseline + preferred - room
              in
                if better best issue cost then { marker: point, label, issue, cost }
                else best
    neighbours = Array.mapMaybe
      ( \line ->
          if Just line.start == parent then Just line.end
          else if Just line.end == parent then Just line.start
          else Nothing
      )
      lines
    roomForChildren = spacing * toNumber (min 3 (Array.length children)) / 4.0
    tryPoint penalty best point =
      let
        Pixels drift = distance (offsetFrom bounds.marker point)
        base = drift + penalty
        dot = marker { center = point }
      in
        if better best Clear base && fitsRegion region dot then scorePoint base best dot else best
    scorePoint base best dot@{ center: point@(Position p) } =
      let
        room = clearanceAround dot
        edge = parent <#> \startPoint -> { start: startPoint, end: point }
        hitsNode line = Array.any (hits line) obstacles
        crossesLine line = Array.any (crosses line) lines
      in
        if room < clearance then best
        else
          let
            issue
              | blocked dot || any hitsNode edge = Obscured
              | any crossesLine edge = Crossing
              | otherwise = Clear
            wall = min (min p.x (region.width - p.x)) (min (p.y - region.top) (region.bottom - p.y))
            crowded = Array.any (narrowAngle origin point) neighbours
            cost = base + preferred - room + 2.0 * max 0.0 (roomForChildren - wall)
              + if crowded then spacing * 0.5 else 0.0
          in
            if not (better best issue cost) then best
            else foldl (tryLabel point edge issue cost) best offsets.all
    origin = fromMaybe bounds.marker parent
    bearing = offsetFrom origin bounds.marker
    Pixels separation = distance bearing
    lengthPenalty = case parent of
      Nothing -> const 0.0
      Just _ -> connectionLengthPenalty rules children
    fallback =
      { marker: bounds.marker
      , label: bounds.label { center = translate bounds.marker offsets.above }
      , issue: NoRoom
      , cost: 0.0
      }
    home = tryPoint (lengthPenalty separation) fallback bounds.marker
    maxRebalanceLength = spacing * 1.65
    fits = home.issue == Clear &&
      (home.cost == 0.0 || mode == Rebalance && separation <= maxRebalanceLength)
  in
    if node == Care || fits then home
    else
      let
        rays = candidateDirections bearing
        radialDivisions = 6
        maximumReach = 3 * radialDivisions
        radii = map (\i -> spacing * toNumber i / toNumber radialDivisions) (Array.range 2 maximumReach)
        tryRadius best radius =
          let
            cost = lengthPenalty radius
          in
            if best.issue == Clear && best.cost <= abs (separation - radius) + cost then best
            else foldl (\winner ray -> tryPoint cost winner (translate origin (scale radius ray))) best rays
      in
        foldl tryRadius home $ Array.sortWith (abs <<< (_ - separation)) radii

placeGraph :: LayoutMode -> Canvas -> Connections -> Distance -> Array Measured -> LayoutResult
placeGraph mode canvas connections (Pixels spacing) measured =
  let
    find items node = Array.find (\n -> n.node == node) items
    subtreeSize = branchSize connections
    contact = inContactGroup connections
    -- Jay's group goes first so we can reserve space around it
    order a b = compare (contact b.node) (contact a.node)
      <> compare (subtreeSize b.node) (subtreeSize a.node)
      <> compare b.bounds.label.halfWidth a.bounds.label.halfWidth
    mobileContactMargin = 48.0
    desktopContactMargin = spacing * 0.42
    margin = if canvas.viewport == Mobile then mobileContactMargin else desktopContactMargin
    pad box = box { halfWidth = box.halfWidth + margin, halfHeight = box.halfHeight + margin }
    contactSpacing = 0.75
    leafLinkSpacing = 0.70
    add placementMode minimumGap unitLength previous item =
      let
        plan = if item.node == Care then previous { boxes = map pad previous.boxes } else previous
        parentNode = parentOf connections item.node
        parent = _.bounds.marker <$> (parentNode >>= find plan.placed)
        childOf n = parentOf connections n.node == Just item.node
        children = map (\child -> child.bounds.marker) (Array.filter childOf measured)
        separation
          | contact item.node = unitLength * contactSpacing
          | Link _ <- (describe item.node).kind, Array.null children = unitLength * leafLinkSpacing
          | otherwise = unitLength
        rules =
          { fromCare: parentNode == Just Care
          , mode: placementMode
          , region: regionFor canvas connections item.node
          , spacing: separation
          , clearance: minimumGap separation
          }
        { marker, label, issue } = placeNode rules plan children parent item
        bounds = nodeBounds marker item.bounds.radius label
        edge = parent <#> \start -> { start, end: marker }
      in
        { worst: max issue plan.worst
        , issues: if issue == Clear then plan.issues else plan.issues + 1
        , boxes: [ markerBox item.node bounds, label ] <> plan.boxes
        , lines: fromMaybe plan.lines (flip Array.cons plan.lines <$> edge)
        , placed: Array.cons (item { bounds = bounds }) plan.placed
        }
    ordered = Array.sortBy order measured
    empty = { worst: Clear, issues: 0, boxes: [], lines: [], placed: [] }
    run placementMode minimumGap unitLength targets =
      let
        result = foldl (add placementMode minimumGap unitLength) empty targets
        layout = measured <#> \item -> fromMaybe item (find result.placed item.node)
        nearBottom box =
          let
            Position p = box.center
          in
            canvas.height - p.y - box.halfHeight <= canvas.height * 0.08
        worst
          | mode == Fresh && canvas.viewport == Mobile && result.worst == Clear &&
              not (Array.any nearBottom result.boxes) = Underfilled
          | otherwise = result.worst
      in
        { worst, issues: result.issues, layout }
    -- On narrow screens the last open space is often above or below Care
    verticalSpread = 1.3
    spreadVertically item@{ node, bounds }
      | node == Care || contact node = item
      | otherwise =
          let
            Position p = bounds.marker
            middle = canvas.height / 2.0
            marker = Position $ p { y = middle + verticalSpread * (p.y - middle) }
          in
            item { bounds = bounds { marker = marker } }
    compact = const 3.0
    regular length = clamp 6.0 12.0 (length * 0.055)
    widerSpacing = spacing * 1.25
    fresh targets =
      let
        retry threshold unitLength previous
          | previous.worst < threshold = previous
          | otherwise = betterLayout previous (run Fresh compact unitLength targets)
        best = run Fresh regular spacing targets
          # retry Crossing spacing
          # retry Obscured widerSpacing
      in
        if canvas.viewport == Mobile && best.worst >= Obscured then
          betterLayout best (run Fresh compact widerSpacing (map spreadVertically targets))
        else best
  in
    case mode of
      Fresh -> fresh ordered
      Rebalance ->
        let
          existing = run Rebalance compact spacing ordered
        in
          if existing.worst == Clear then existing else betterLayout existing (fresh ordered)
