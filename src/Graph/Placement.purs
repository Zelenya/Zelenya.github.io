module Graph.Placement
  ( LayoutMode(..)
  , LayoutIssue(..)
  , LayoutResult
  , placeGraph
  , placeCandidate
  , moveBranch
  , previewLanding
  , shuffle
  , betterLayout
  , branchSpacing
  , freshLabelGap
  , usesInitialCaption
  )
  where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Either (Either(..), either)
import Data.Foldable (and, any, foldl, foldM, sum)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Number (abs, pi, sqrt)
import Graph.Connections
  (Connections, belongsToBranch, parentOf, original, reconnect, shuffleOptions)
import Graph.Geometry
  (Distance(..), NodeBounds, Offset(..), Position(..), Radians(..), Rectangle, Segment)
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Measured, Viewport(..), Branches, branches, inContactGroup, regionFor)
import Graph.Model (findNode, Connection, Node(..), describe)
import Hylograph.Forces.Contain as Contain
import Random.LCG (Seed)

markerBox :: Node -> NodeBounds -> Rectangle
markerBox node b = Geometry.square b.marker radius
  where
  radius = if node == Care then b.radius + 14.0 else max 10.0 (b.radius + 3.0)

data LayoutMode = Fresh | Rebalance
  derive (Eq)

-- Constructor order sets severity, then the issue count breaks ties
data LayoutIssue = Clear | Crowded | Crossing Int | Ambiguous | Obscured | NoRoom
  derive (Eq, Ord)

type PlacementState =
  { worst :: LayoutIssue
  , issues :: Int
  , placed :: Array Measured
  , lines :: Array Segment
  , boxes :: Array Rectangle
  }

type Candidate = { item :: Measured, contact :: Boolean, size :: Int }

type LayoutResult = { worst :: LayoutIssue, issues :: Int, layout :: Array Measured }

betterLayout :: LayoutResult -> LayoutResult -> LayoutResult
betterLayout a b = if (compare a.worst b.worst <> compare a.issues b.issues) == GT then b else a

data Effort = Quick | Landing | Thorough
  derive (Eq)

data Search = Standard LayoutMode | Branch Node Effort
  derive (Eq)

-- The wave extends below the text but does not move the caption itself
captionBox :: Search -> Node -> Rectangle -> Rectangle
captionBox search node label
  | (search == Standard Fresh || search == Branch JustDraw Landing)
    && (node == Play || node == Art) =
    label
      { center = Geometry.translate label.center (Offset { x: 0.0, y: 3.5 })
      , halfHeight = label.halfHeight + 3.5
      }
  | otherwise = label

freshLabelGap :: Number
freshLabelGap = 10.0

leftOfMarker :: Number -> Rectangle -> Offset
leftOfMarker gap label = Offset { x: -(gap + label.halfWidth), y: 0.0 }

usesInitialCaption :: Measured -> Boolean
usesInitialCaption { node, bounds } =
  node == Care && bounds.label.center == Geometry.translate bounds.marker offset
  where
  offset = leftOfMarker (bounds.radius + freshLabelGap) bounds.label

type Shuffle = { connections :: Connections, layout :: Array Measured, moves :: Array Connection }

branchSpacing :: Canvas -> Array Measured -> Number
branchSpacing { width, height } items = sqrt (width * height / toNumber (Array.length items)) * 0.85

-- Only move nearby branches and never carry an earlier move along
shuffle :: Seed -> Canvas -> Array Measured -> Shuffle
shuffle seed canvas measured = foldl tryMove initial options.candidates
  where
  options = shuffleOptions seed
  spacing = branchSpacing canvas measured
  size = (branches original).size
  initial = { connections: original, layout: measured, moves: [] }
  nearby a b = Geometry.distanceBetween a.bounds.marker b.bounds.marker <= Pixels (spacing * 1.6)

  overlaps connections child { child: other } = (parentOf original other == parentOf original child)
    || belongsToBranch connections child other
    || belongsToBranch connections other child

  tryMove state@{ connections, layout, moves } edge@{ child } = fromMaybe state do
    guard (Array.length moves < options.count)
    guard (not (Array.any (overlaps connections child) moves))
    -- Include carried leaves in the four-marker limit
    guard (size child + sum (map (size <<< _.child) moves) <= 4)
    next <- reconnect connections edge
    let
      result = placeBranch canvas next child layout Quick
    guard (result.worst == Clear)
    guard (and (Array.zipWith nearby layout result.layout))
    pure { connections: next, layout: result.layout, moves: Array.snoc moves edge }

-- Only a clear first choice earns a layout preference, never the tighter fallback
previewLanding :: Canvas -> Array Measured -> Maybe Measured
previewLanding canvas measured = do
  joined <- reconnect original { child: JustDraw, parent: Art }
  let
    result = placeBranch canvas joined JustDraw measured Landing
  guard (result.worst == Clear)
  findNode result.layout JustDraw

placeBranch :: Canvas -> Connections -> Node -> Array Measured -> Effort -> LayoutResult
placeBranch canvas connections child measured effort =
  place (Branch child effort) Nothing canvas (branches connections) spacing measured
  where
  spacing = Pixels (branchSpacing canvas measured)

moveBranch :: Canvas -> Connections -> Node -> Array Measured -> Array Measured
moveBranch canvas connections child measured =
  if result.worst == NoRoom then measured else result.layout
  where
  attempt = placeBranch canvas connections child measured
  first
    | child == JustDraw && parentOf connections child == Just Art = attempt Landing
    | otherwise = attempt Quick
  result = if first.worst == Clear then first else betterLayout first (attempt Thorough)

placeGraph :: LayoutMode -> Canvas -> Branches -> Distance -> Array Measured -> LayoutResult
placeGraph mode = place (Standard mode) Nothing

placeCandidate ::
  Maybe LayoutResult -> Canvas -> Branches -> Distance -> Array Measured -> LayoutResult
placeCandidate = place (Standard Fresh)

place ::
  Search -> Maybe LayoutResult -> Canvas -> Branches -> Distance -> Array Measured -> LayoutResult
place search previous canvas@{ viewport } graph (Pixels spacing) measured =
  either identity finish (foldM step reserved ordered)
  where
  fresh = search == Standard Fresh
  resizing = search == Standard Rebalance
  thoroughLimit = 3400
  { local, clearance, limit } = case search of
    Standard Rebalance -> { local: false, clearance: 2.0, limit: 420 }
    Standard Fresh -> { local: false, clearance: 3.0, limit: 420 }
    Branch _ Quick -> { local: true, clearance: 3.0, limit: 420 }
    Branch _ Landing -> { local: true, clearance: 6.0, limit: thoroughLimit }
    Branch _ Thorough -> { local: true, clearance: 2.0, limit: thoroughLimit }
  -- Jay's group goes first so we can reserve space around it
  priority item@{ node } = { item, contact: inContactGroup graph node, size: graph.size node }
  order a b = compare b.contact a.contact
    <> compare b.size a.size
    <> compare b.item.bounds.label.halfWidth a.item.bounds.label.halfWidth
  margin = if viewport == Mobile then 9.0 else min 28.0 (canvas.width * 0.016)
  padding = spacing * 0.42
  pad box = box { halfWidth = box.halfWidth + padding, halfHeight = box.halfHeight + padding }
  parentFor plan node = graph.parent node >>= findNode plan.placed
  reserve :: PlacementState -> Measured -> LayoutIssue -> PlacementState
  reserve plan item@{ node, bounds } issue =
    { worst: max issue plan.worst
    , issues: if issue == Clear then plan.issues else plan.issues + 1
    , boxes: [ markerBox node bounds, caption ] <> boxes
    , lines: maybe plan.lines (flip Array.cons plan.lines) edge
    , placed: Array.cons item plan.placed
    }
    where
    -- On phones the contact group already has its own region
    boxes = if node == Care && viewport == Desktop then map pad plan.boxes else plan.boxes
    caption = captionBox search node bounds.label
    edge = parentFor plan node <#> \p -> { start: p.bounds.marker, end: bounds.marker }
  movable { item } = case search of
    Standard _ -> true
    Branch child _ -> Array.elem child (graph.path item.node)
  sorted = Array.sortBy order (map priority measured)
  { yes: ordered, no: stationary } = Array.partition movable sorted
  empty = { worst: Clear, issues: 0, boxes: [], lines: [], placed: [] }
  keep plan { item } = reserve plan item Clear
  reserved = foldl keep empty stationary
  finish plan = { worst: plan.worst, issues: plan.issues, layout: map placed measured }
    where
    placed item = fromMaybe item (findNode plan.placed item.node)

  -- Search only the open space left by the previously reserved nodes.
  placeNext :: PlacementState -> Candidate -> PlacementState
  placeNext plan@{ boxes, lines, placed } { item: item@{ node, bounds }, contact, size } =
    reserve plan (item { bounds = result }) choice.issue
    where
    result = Geometry.nodeBounds choice.marker bounds.radius choice.label
    choice = if node == Care then check clearance fallback bounds.marker else spiral 0 fallback
    parentItem = parentFor plan node
    separation
      | contact = spacing * 0.75
      | local = spacing
      -- Keep enough room for labels on branches deepened by reconnecting
      | otherwise = spacing * 2.0 / toNumber (min 4 (Array.length (graph.path node)))
    children
      | fresh && node /= Care && size > 1 =
        map _.bounds.marker $ Array.filter (\child -> graph.parent child.node == Just node) measured
      | otherwise = []
    region = regionFor canvas graph node
    parent = _.bounds.marker <$> parentItem
    origin = fromMaybe bounds.marker parent
    limitReach =
      Pixels (separation * if local then 0.53 else if viewport == Mobile then 2.5 else 1.42)
    preferred
      | resizing = bounds.marker
      | otherwise = Geometry.translate origin
        $ Geometry.limit limitReach (Geometry.offsetFrom origin bounds.marker)
    dot = markerBox node bounds
    -- Match the square link targets in graph.css
    targetRadius = 22.0
    markerInset = max margin (targetRadius - dot.halfWidth)
    -- Preserve the tighter label gap after reconnecting, even if fonts resize
    gap = bounds.radius + case search of
      Standard Fresh -> freshLabelGap
      Standard Rebalance -> clamp 7.0 freshLabelGap
        (Geometry.axisGap (Geometry.square bounds.marker bounds.radius) bounds.label)
      Branch _ _ -> 7.0
    above = Offset { x: 0.0, y: -(gap + bounds.label.halfHeight) }
    side = Offset { x: gap + bounds.label.halfWidth, y: 0.0 }
    diagonals = [ -1.0, 1.0 ] >>= \x -> [ -1.0, 1.0 ] <#> \y ->
      Offset { x: x * 0.75 * bounds.label.halfWidth, y: y * (gap + bounds.label.halfHeight) }
    -- Care is already visible, so moving its caption would cause a jump
    axes
      | node == Care = [ leftOfMarker gap bounds.label, above ]
      | viewport == Desktop = [ side, above ]
      | otherwise = [ above, side ]
    offsets = (axes >>= \axis -> [ axis, Geometry.scale (-1.0) axis ]) <> diagonals
    labelAt point offset = bounds.label { center = Geometry.translate point offset }
    coversChild offset = Array.any
      (\end -> Geometry.intersects 2.0 { start: bounds.marker, end } (labelAt bounds.marker offset))
      children
    labels
      | fresh && Array.null children = offsets
      | fresh = Array.sortWith coversChild offsets
      | otherwise = Array.sortWith
        (Geometry.distanceBetween bounds.label.center <<< _.center <<< labelAt bounds.marker)
        offsets
    overlaps minimumGap box other = Geometry.axisGap box other < minimumGap
    fits minimumGap inset box@{ center: Position p, halfWidth, halfHeight } =
      Contain.project region inset halfWidth halfHeight p.x p.y
        == p
        && not (Array.any (overlaps minimumGap box) boxes)
    lineGap = if fresh then 1.5 else 0.5
    hits = Geometry.intersects lineGap
    crossesBox marginPx box = Array.any (flip (Geometry.intersects marginPx) box) lines
    blocked = crossesBox lineGap
    visibleObstacle { bounds: b } =
      if Just b.marker == parent then Nothing else Just (Geometry.square b.marker b.radius)
    fixed = Array.mapMaybe visibleObstacle placed
    centerMarker = _.bounds.marker <$> findNode placed Care
    -- A reattached branch near Care can look connected to the wrong parent
    ambiguous marker center
      | (describe node).mainParent == Just Care && Just center /= parent =
        Geometry.distanceBetween center marker < Geometry.distanceBetween origin marker
      | fresh = Geometry.distanceBetween center marker < Geometry.distanceBetween center origin
      | otherwise = false
    neighbour line
      | Just line.start == parent = Just (Geometry.offsetFrom origin line.end)
      -- A branch can fold back over its new parent’s incoming link
      | local && Just line.end == parent = Just (Geometry.offsetFrom origin line.start)
      | otherwise = Nothing
    neighbours = if resizing then [] else Array.mapMaybe neighbour lines
    -- A 15° gap keeps sibling lines distinct (tan 15° ≈ 0.27)
    crowded marker = Array.any close neighbours
      where
      Offset u = Geometry.offsetFrom origin marker
      close (Offset v) = abs (u.x * v.y - u.y * v.x) < 0.27 * (u.x * v.x + u.y * v.y)
    -- The ink on these links needs a clear path past the parent caption
    ink = case _.node <$> parentItem of
      Just Art -> fresh || (local && node == JustDraw)
      Just Drawing -> fresh && (node == Instagram || node == Behance)
      _ -> false
    parentCaption = parentItem <#> \p -> captionBox search p.node p.bounds.label
    obstacles = Array.filter (\box -> Just box.center /= parent && Just box /= parentCaption) boxes
    covered line =
      (ink && any (Geometry.intersects 6.0 line) parentCaption) || Array.any (hits line) obstacles
    landing = search == Branch JustDraw Landing && node == JustDraw
    play = _.bounds.marker <$> findNode placed Play
    tooShort point
      | landing =
        distance bounds.marker < Pixels 72.0 || any (\p -> distance p <= distance origin) play
        where
        distance = Geometry.distanceBetween point
      | otherwise =
        fresh && any (\p -> Geometry.distanceBetween p point < Pixels (separation * 0.53)) parent
    -- Prefer a roomier caption, keeping the first valid one as a fallback
    separated label =
      not (crossesBox 8.0 label || Array.any (overlaps labelGap label <<< _.bounds.label) placed)
      where
      labelGap = if fresh then 24.0 else 16.0
    caption marker valid = case Array.find valid options of
      Just first
        | (fresh || landing) && not (separated first) ->
          Just $ fromMaybe first (Array.find (\label -> separated label && valid label) options)
      found -> found
      where
      options = map (labelAt marker) labels
    -- Keep each hidden social caption closer to its own icon than to its sibling
    sibling
      | fresh && node == Instagram = findNode placed Behance
      | fresh && node == Behance = findNode placed Instagram
      | otherwise = Nothing
    misplaced marker label { bounds: other } =
      close (Geometry.square marker bounds.radius) other.label
        || close (Geometry.square other.marker other.radius) label
      where
      close = overlaps (freshLabelGap + 6.0)
    target marker = Geometry.square marker targetRadius
    targets = map (target <<< _.bounds.marker) placed
    check minimumGap best marker
      | tooShort marker || not (fits minimumGap markerInset (dot { center = marker })) = best
      | Array.any (overlaps 0.0 (target marker)) targets = best
      | otherwise = fromMaybe best do
        guard (issue < best.issue && not coversMarker)
        label <- caption marker valid
        pure { marker, label, issue }
        where
        box = dot { center = marker }
        edge = parent <#> \start -> { start, end: marker }
        issue
          | blocked box || any covered edge = Obscured
          | any (ambiguous marker) centerMarker = Ambiguous
          | Just link <- edge = case Array.length (Array.filter (Geometry.crosses link) lines) of
            0 -> if crowded marker then Crowded else Clear
            count -> Crossing count
          | otherwise = Clear
        valid label =
          fits minimumGap margin area && not
            (blocked area || any (flip hits area) edge || any (misplaced marker label) sibling)
          where
          area = captionBox search node label
        -- If space runs out, allow lines behind labels but never through markers
        hitsMarker line = Array.any (Geometry.intersects 3.0 line) fixed
        coversMarker = issue
          == Obscured
          && (any hitsMarker edge || crossesBox 3.0 (Geometry.square marker bounds.radius))
    fallback = { marker: bounds.marker, label: labelAt bounds.marker above, issue: NoRoom }
    -- A golden-angle spiral samples the disk evenly without sorting a grid
    spiral index best
      | best.issue == Clear = best
      -- Keep the scaled layout, even if an existing connection crosses another
      | resizing && index == 1 && best.issue < Ambiguous = best
      -- Tight angles alone should never trigger a full layout retry
      | best.issue == Crowded && index > 24 = best { issue = Clear }
      | index > limit && (best.issue /= NoRoom || index > thoroughLimit) = best
      | otherwise = spiral (index + 1) (check minimumGap best point)
        where
        -- Try the caption gap near the preferred point before allowing a tighter fit.
        minimumGap = if fresh && index < 8 then freshLabelGap else clearance
        n = toNumber index
        radius = separation * 3.0 * sqrt (n / toNumber limit)
        ray = Geometry.unitVector (Radians (pi * (3.0 - sqrt 5.0) * n))
        point = Geometry.translate preferred (Geometry.scale radius ray)

  -- Severity can only increase. Ties can still win on issue count.
  step :: PlacementState -> Candidate -> Either LayoutResult PlacementState
  step plan item = case previous of
    Just best
      | next.worst > best.worst -> Left best
    _ -> Right next
    where
    next = placeNext plan item
