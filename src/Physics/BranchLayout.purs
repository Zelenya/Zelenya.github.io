module Physics.BranchLayout (Reconnection, arrange) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Number (abs, cos, pi, sin, sqrt)
import Data.Number as Number
import Graph.Connections (Connections, lineage, original, parentOf)
import Graph.Geometry (Distance(..), Offset(..), Position(..), distance, offsetFrom, translate)
import Graph.Layout (Viewport(..))
import Graph.Model (Kind(..), Node(..), describe)
import Physics.Spacing (Measured, NodeBounds, Rectangle, axisGap)

type Reconnection = { child :: Node, previous :: Array Measured }
type Area = { width :: Number, height :: Number, viewport :: Viewport }
type Segment = { start :: Position, end :: Position }
type Direction = { x :: Number, y :: Number }

newtype Cost = Cost Number
  derive (Eq, Ord)

addCost :: Cost -> Cost -> Cost
addCost (Cost a) (Cost b) = Cost (a + b)

type Candidate = { bounds :: NodeBounds, cost :: Cost }

type Search =
  { area :: Area
  , lines :: Array Segment
  , boxes :: Array Rectangle
  , barriers :: Array Rectangle
  , excluded :: Array Position
  , childCount :: Int
  , parentPosition :: Position
  }

type MarkerChoice = { edge :: Segment, direction :: Direction, space :: Distance, cost :: Cost }

penalties ::
  { obstructedConnection :: Number
  , obstructedNode :: Number
  , crossing :: Number
  , fallback :: Number
  }
penalties =
  { obstructedConnection: 1400.0, obstructedNode: 1200.0, crossing: 480.0, fallback: 10000.0 }

retryThreshold :: Cost
retryThreshold = Cost 950.0

minimumClearance :: Distance
minimumClearance = Pixels 5.0

preferredClearance :: Distance
preferredClearance = Pixels 22.0

moveBounds :: NodeBounds -> Position -> Position -> NodeBounds
moveBounds home marker@(Position m) center@(Position c) =
  let
    label = home.label { center = center }
    left = min (m.x - home.radius) (c.x - label.halfWidth)
    right = max (m.x + home.radius) (c.x + label.halfWidth)
    top = min (m.y - home.radius) (c.y - label.halfHeight)
    bottom = max (m.y + home.radius) (c.y + label.halfHeight)
    footprint =
      { center: Position { x: (left + right) / 2.0, y: (top + bottom) / 2.0 }
      , halfWidth: (right - left) / 2.0
      , halfHeight: (bottom - top) / 2.0
      }
  in
    { marker, radius: home.radius, label, footprint }

markerBox :: Node -> NodeBounds -> Rectangle
markerBox node b =
  let
    padding = if node == Care then 14.0 else 3.0
    radius = b.radius + padding
  in
    { center: b.marker, halfWidth: radius, halfHeight: radius }

inside :: Area -> Rectangle -> Boolean
inside area { center: Position p, halfWidth, halfHeight } =
  let
    margin = 8.0
  in
    min p.x (area.width - p.x)
      >= halfWidth
      + margin
      && min p.y (area.height - p.y)
      >= halfHeight
      + margin

-- Test the two box axes and the normal of the line segment
intersects :: Segment -> Rectangle -> Boolean
intersects { start: Position a, end: Position b } { center: Position p, halfWidth, halfHeight } =
  let
    padding = 2.0
    x = halfWidth + padding
    y = halfHeight + padding
    dx = b.x - a.x
    dy = b.y - a.y
  in
    (a.x <= p.x + x || b.x <= p.x + x)
      && (a.x >= p.x - x || b.x >= p.x - x)
      && (a.y <= p.y + y || b.y <= p.y + y)
      && (a.y >= p.y - y || b.y >= p.y - y)
      && abs ((p.y - a.y) * dx - (p.x - a.x) * dy)
      <= x
      * abs dy
      + y
      * abs dx

crosses :: Segment -> Segment -> Boolean
crosses a b = opposite a b && opposite b a
  where
  opposite edge other =
    let
      Offset d = offsetFrom edge.start edge.end
      side point =
        let
          Offset p = offsetFrom edge.start point
        in
          d.x * p.y - d.y * p.x
    in
      side other.start * side other.end < 0.0

directions :: Array Direction
directions = Array.range 0 31 <#> \i ->
  let
    angle = toNumber i * pi / 16.0
  in
    { x: cos angle, y: sin angle }

distanceMultipliers :: Array Number
distanceMultipliers =
  [ 1.0, 0.82, 1.18, 0.66, 1.4, 0.5, 1.65, 1.9, 2.25, 2.65, 3.2, 4.0, 5.0, 6.5, 8.0, 10.0, 12.0 ]

preferredDistance :: Area -> Node -> Distance
preferredDistance area node =
  let
    radius = case area.viewport of
      Mobile -> 88.0
      Desktop -> clamp 88.0 162.0 (area.width * 0.095)
  in
    Pixels case (describe node).kind of
      Link _ -> radius * 0.8
      Project _ -> radius
      Concept -> radius
      CareRoot -> radius
      Contact -> radius

childWeight :: Search -> Number
childWeight search = toNumber (min search.childCount 4)

better :: Maybe Candidate -> Cost -> Boolean
better best (Cost value) = case best of
  Nothing -> true
  Just { cost: Cost limit } -> value < limit

canStay :: Search -> NodeBounds -> Rectangle -> Distance -> Distance -> Boolean
canStay search home marker (Pixels originalDistance) (Pixels preferred) =
  let
    line = { start: search.parentPosition, end: home.marker }
    clear box = axisGap home.label box > 4.0 && axisGap marker box > 3.0
  in
    Array.null search.excluded
      && originalDistance
      < preferred
      * (1.85 + childWeight search * 0.18)
      && originalDistance
      > preferred
      * 0.65
      && not (Array.any (intersects line) (Array.cons home.label search.barriers))
      && not (Array.any (crosses line) search.lines)
      && not
           ( Array.any (\other -> intersects other marker || intersects other home.label)
               search.lines
           )
      && Array.all clear search.boxes

-- Stop at the first gap too narrow for a marker or label
clearance :: Search -> Rectangle -> Distance
clearance search box = Pixels (scan 0 preferred)
  where
  Pixels preferred = preferredClearance
  Pixels required = minimumClearance
  scan i space = case Array.index search.boxes i of
    Nothing -> space
    Just other ->
      let
        gap = axisGap box other
      in
        if gap < required then gap else scan (i + 1) (Number.min gap space)

obstruction :: Array Segment -> Rectangle -> Number
obstruction lines box =
  if Array.any (flip intersects box) lines then penalties.obstructedNode else 0.0

scoreMarker :: Search -> Distance -> Segment -> Rectangle -> Cost -> Cost
scoreMarker search (Pixels preferred) edge marker (Cost base) =
  let
    range = preferred * 1.25
    proximity box =
      let
        Offset d = offsetFrom box.center marker.center
        squared = d.x * d.x + d.y * d.y
      in
        if squared < range * range then 1.0 - sqrt squared / range else 0.0
    crowding =
      if search.childCount == 0
      then 0.0
      else foldl (\n box -> n + proximity box) 0.0 search.boxes * (15.0 + childWeight search * 7.0)
    blocked =
      if Array.any (intersects edge) search.barriers then penalties.obstructedConnection else 0.0
    crossing = if Array.any (crosses edge) search.lines then penalties.crossing else 0.0
  in
    Cost $ base + crowding + blocked + crossing + obstruction search.lines marker

scoreLabel :: Search -> NodeBounds -> MarkerChoice -> Maybe Candidate -> Offset -> Maybe Candidate
scoreLabel search
  home
  { edge, direction, space: Pixels space, cost: Cost markerCost }
  best
  offset@(Offset axis) =
  let
    marker = edge.end
    label = home.label { center = translate marker offset }
    originalOffset = offsetFrom home.marker home.label.center
    Pixels travel = distance (offsetFrom (translate marker originalOffset) label.center)
    outward =
      if axis.x == 0.0 then direction.y * axis.y / abs axis.y else direction.x * axis.x / abs axis.x
    -- On phones, leave a vertical path for the rest of the branch
    pathCost =
      if search.area.viewport == Mobile && axis.y /= 0.0 then childWeight search * 15.0 else 0.0
    travelCost = min 22.0 (travel * 0.33)
    directionCost = (1.0 - outward) * 14.0
    base = markerCost + pathCost + travelCost + directionCost
  in
    if not (better best (Cost base) && inside search.area label) || intersects edge label
    then best
    else
      let
        Pixels labelSpace = clearance search label
        room = Number.min space labelSpace
        Pixels desired = preferredClearance
        score = base + (desired - room) * 1.8
      in
        if Pixels room < minimumClearance || not (better best (Cost score))
        then best
        else
          let
            final = Cost $ score + obstruction search.lines label
          in
            if better best final
            then Just { bounds: moveBounds home marker label.center, cost: final }
            else best

labelOffsets :: NodeBounds -> Array Offset
labelOffsets home =
  let
    gap = 10.0
    width = home.label.halfWidth + home.radius + gap
    height = home.label.halfHeight + home.radius + gap
  in
    [ Offset { x: width, y: 0.0 }
    , Offset { x: -width, y: 0.0 }
    , Offset { x: 0.0, y: height }
    , Offset { x: 0.0, y: -height }
    ]

choosePlacement :: Search -> Measured -> Maybe Candidate
choosePlacement search { node, bounds: home } =
  let
    preferred@(Pixels radius) = preferredDistance search.area node
    markerAtHome = markerBox node home
    Offset originalOffset = offsetFrom search.parentPosition home.marker
    Pixels originalDistance = distance (Offset originalOffset)
    sides = labelOffsets home
    driftWeight = 0.65 + childWeight search * 0.35
    driftCost d = min 240.0 (d * driftWeight)
    ring best scale =
      let
        distanceCost = abs (1.0 - scale) * 100.0
        tryDirection winner direction =
          let
            marker = translate search.parentPosition
              $ Offset { x: direction.x * radius * scale, y: direction.y * radius * scale }
            mark = markerAtHome { center = marker }
            edge = { start: search.parentPosition, end: marker }
            alignment = (direction.x * originalOffset.x + direction.y * originalOffset.y)
              / max 1.0 originalDistance
            Pixels drift = distance (offsetFrom home.marker marker)
            directionCost = (1.0 - alignment) * 28.0
            base = Cost $ distanceCost + directionCost + driftCost drift
            tried p = distance (offsetFrom p marker) < Pixels (radius * 0.7)
          in
            if
              not (better winner base && inside search.area mark) || Array.any tried search.excluded
            then winner
            else
              let
                space = clearance search mark
              in
                if space < minimumClearance
                then winner
                else
                  let
                    cost = scoreMarker search preferred edge mark base
                  in
                    if better winner cost
                    then
                      foldl (scoreLabel search home { edge, direction, space, cost }) winner sides
                    else winner
        -- Skip the ring if even its closest point would cost too much
        lowerBound = Cost $ distanceCost + driftCost (abs (originalDistance - radius * scale))
      in
        if better best lowerBound then foldl tryDirection best directions else best
  in
    if canStay search home markerAtHome (Pixels originalDistance) preferred
    then Just { bounds: home, cost: Cost 0.0 }
    else foldl ring Nothing distanceMultipliers

-- Leave unrelated branches in place and position parents before their children
arrange ::
  forall r.
  { width :: Number, height :: Number, viewport :: Viewport | r } ->
  Connections ->
  Maybe Reconnection ->
  Array Measured ->
  Array Measured
arrange { width, height, viewport } connections reconnection homes
  | connections == original = homes
  | otherwise =
    let
      area = { width, height, viewport }
      path item = lineage connections item.node
      changed node = case reconnection of
        Just edit -> node == edit.child
        Nothing -> parentOf connections node /= (describe node).mainParent
      moves = Array.any changed <<< path
      moving = Array.filter moves homes
      fixed = Array.filter (not <<< moves) (fromMaybe homes (_.previous <$> reconnection))
      locate items node = Array.find (\item -> item.node == node) items
      parentPosition items node = _.bounds.marker <$> (parentOf connections node >>= locate items)
      edge items item = parentPosition items item.node <#> \start ->
        { start, end: item.bounds.marker }
      rank item =
        { item
        , depth: Array.length (path item)
        , childCount:
            Array.length (Array.filter (\n -> parentOf connections n.node == Just item.node) moving)
        }
      order a b = compare a.depth b.depth
        <> compare b.childCount a.childCount
        <> compare b.item.bounds.label.halfWidth a.item.bounds.label.halfWidth
      ordered = Array.sortBy order (map rank moving)
      -- Costs only increase as we place more nodes, so a losing retry can stop early
      place costLimit excluded partial@{ placed, lines, cost } { item, childCount }
        | cost >= costLimit && isJust reconnection = partial
        | otherwise =
          let
            candidate = do
              start <- parentPosition placed item.node
              let
                boxes = placed >>= \{ node, bounds } -> [ markerBox node bounds, bounds.label ]
              choosePlacement
                { area
                , lines
                , boxes
                , childCount
                , parentPosition: start
                , barriers: Array.filter (\box -> box.center /= start) boxes
                , excluded: if changed item.node then excluded else []
                }
                item
            chosen = fromMaybe { bounds: item.bounds, cost: Cost penalties.fallback } candidate
            next = item { bounds = chosen.bounds }
          in
            { placed: Array.cons next placed
            , lines: fromMaybe lines (flip Array.cons lines <$> edge placed next)
            , cost: addCost cost chosen.cost
            }
      plan costLimit excluded = foldl (place costLimit excluded)
        { placed: fixed, lines: Array.mapMaybe (edge fixed) fixed, cost: Cost 0.0 } ordered
      -- Try a different starting point if the branch ran out of room for its children
      retryLayout attempts excluded previous best
        | attempts == 0 || best.cost < retryThreshold = best
        | otherwise =
          let
            roots = Array.filter (changed <<< _.node) previous.placed
            avoid = excluded <> map (\r -> r.bounds.marker) roots
            alternative = plan best.cost avoid
            winner = if alternative.cost < best.cost then alternative else best
          in
            retryLayout (attempts - 1) avoid alternative winner
      maxRetries = 3
      first = plan (Cost Number.infinity) []
      result = retryLayout maxRetries [] first first
    in
      homes <#> \item -> fromMaybe item (locate result.placed item.node)
