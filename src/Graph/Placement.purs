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
import Data.Foldable (and, any, foldl, foldM, foldMap)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Monoid.Additive (Additive(..))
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
markerBox node b = do
  let
    radius = if node == Care then b.radius + 14.0 else max 10.0 (b.radius + 3.0)
  { center: b.marker, halfWidth: radius, halfHeight: radius }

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
usesInitialCaption { node, bounds } = do
  let
    offset = leftOfMarker (bounds.radius + freshLabelGap) bounds.label
  node == Care && bounds.label.center == Geometry.translate bounds.marker offset

placeNode ::
  { viewport :: Viewport
  , region :: Contain.Region
  , margin :: Number
  , spacing :: Number
  , search :: Search
  } ->
  PlacementState ->
  Maybe Measured ->
  Array Position ->
  Measured ->
  { marker :: Position, label :: Rectangle, issue :: LayoutIssue }
placeNode { viewport, region, margin, spacing, search }
  { boxes, lines, placed }
  parentItem
  children
  { node, bounds } = if node == Care then check fallback bounds.marker else spiral 0 fallback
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
  parent = _.bounds.marker <$> parentItem
  origin = fromMaybe bounds.marker parent
  limitReach = Pixels (spacing * if local then 0.53 else if viewport == Mobile then 2.0 else 1.42)
  preferred
    | resizing = bounds.marker
    | otherwise = Geometry.translate origin
      $ Geometry.limit limitReach (Geometry.offsetFrom origin bounds.marker)
  dot = markerBox node bounds
  -- Match the square link targets in graph.css
  targetRadius = 22.0
  markerInset = max margin (targetRadius - dot.halfWidth)
  visible center radius = { center, halfWidth: radius, halfHeight: radius }
  -- Preserve the tighter label gap after reconnecting, even if fonts resize
  gap = bounds.radius + case search of
    Standard Fresh -> freshLabelGap
    Standard Rebalance ->
      clamp 7.0 freshLabelGap (Geometry.axisGap (visible bounds.marker bounds.radius) bounds.label)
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
    | fresh && (node == Care || Array.null children) = offsets
    | fresh = Array.sortWith coversChild offsets
    | otherwise = Array.sortWith
      (Geometry.distanceBetween bounds.label.center <<< _.center <<< labelAt bounds.marker) offsets
  fits inset box@{ center: Position p, halfWidth, halfHeight } =
    inside && not (Array.any (\other -> Geometry.axisGap box other < clearance) boxes)
    where
    clipped = Contain.project region inset halfWidth halfHeight p.x p.y
    inside = clipped.x == p.x && clipped.y == p.y
  hits = Geometry.intersects (if fresh then 1.5 else 0.5)
  blocked box = Array.any (flip hits box) lines
  visibleObstacle { bounds: b } =
    if Just b.marker == parent then Nothing else Just (visible b.marker b.radius)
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
      fresh && any (\p -> Geometry.distanceBetween p point < Pixels (spacing * 0.53)) parent
  -- Prefer a roomier caption, keeping the first valid one as a fallback
  separated label =
    not (Array.any (\other -> Geometry.axisGap label other.bounds.label < 16.0) placed)
      && not (Array.any (flip (Geometry.intersects 8.0) label) lines)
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
  misplaced marker label { bounds: other } = close (visible marker bounds.radius) other.label
    || close (visible other.marker other.radius) label
    where
    close icon text = Geometry.axisGap icon text < freshLabelGap + 6.0
  target marker = visible marker targetRadius
  targets = map (target <<< _.bounds.marker) placed
  check best marker
    | tooShort marker || not (fits markerInset (dot { center = marker })) = best
    | Array.any (\other -> Geometry.axisGap (target marker) other < 0.0) targets = best
    | otherwise =
      if issue >= best.issue || coversMarker
      then best
      else case caption marker valid of
        Nothing -> best
        Just label -> { marker, label, issue }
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
      valid label = fits margin area
        && not (blocked area || any (flip hits area) edge || any (misplaced marker label) sibling)
        where
        area = captionBox search node label
      -- If space runs out, allow lines behind labels but never through markers
      hitsMarker line = Array.any (Geometry.intersects 3.0 line) fixed
      coversMarker
        | issue == Obscured = any hitsMarker edge
          || Array.any (flip (Geometry.intersects 3.0) (visible marker bounds.radius)) lines
        | otherwise = false
  fallback = { marker: bounds.marker, label: labelAt bounds.marker above, issue: NoRoom }
  -- A golden-angle spiral samples the disk evenly without sorting a grid
  spiral index best
    | best.issue == Clear = best
    -- Keep the scaled layout, even if an existing connection crosses another
    | resizing && index == 1 && best.issue < Ambiguous = best
    -- Tight angles alone should never trigger a full layout retry
    | best.issue == Crowded && index > 24 = best { issue = Clear }
    | index > limit && (best.issue /= NoRoom || index > thoroughLimit) = best
    | otherwise = spiral (index + 1) (check best point)
      where
      n = toNumber index
      radius = spacing * 3.0 * sqrt (n / toNumber limit)
      ray = Geometry.unitVector (Radians (pi * (3.0 - sqrt 5.0) * n))
      point = Geometry.translate preferred (Geometry.scale radius ray)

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
    let
      Additive carried = foldMap (Additive <<< size <<< _.child) moves
    guard (size child + carried <= 4)
    next <- reconnect connections edge
    let
      result = place (Branch child Quick) Nothing canvas (branches next) (Pixels spacing) layout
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
place search previous canvas@{ viewport } graph (Pixels spacing) measured = case previous of
  Nothing -> finish (foldl add reserved ordered)
  Just best -> fromMaybe best (finish <$> foldM step reserved ordered)
    where
    -- Severity can only increase. Ties can still win on issue count.
    step plan item = if next.worst > best.worst then Nothing else Just next
      where
      next = add plan item
  where
  -- Jay's group goes first so we can reserve space around it
  priority item@{ node } = { item, contact: inContactGroup graph node, size: graph.size node }
  order a b = compare b.contact a.contact
    <> compare b.size a.size
    <> compare b.item.bounds.label.halfWidth a.item.bounds.label.halfWidth
  margin = spacing * 0.42
  pad box = box { halfWidth = box.halfWidth + margin, halfHeight = box.halfHeight + margin }
  parentOfItem plan node = graph.parent node >>= findNode plan.placed
  reserve plan item@{ node, bounds } issue =
    { worst: max issue plan.worst
    , issues: if issue == Clear then plan.issues else plan.issues + 1
    , boxes: [ markerBox node bounds, caption ] <> boxes
    , lines: fromMaybe plan.lines (flip Array.cons plan.lines <$> edge)
    , placed: Array.cons item plan.placed
    }
    where
    -- On phones the contact group already has its own region
    boxes = if node == Care && viewport == Desktop then map pad plan.boxes else plan.boxes
    caption = captionBox search node bounds.label
    edge = parentOfItem plan node <#> \p -> { start: p.bounds.marker, end: bounds.marker }
  inset = if viewport == Mobile then 9.0 else min 28.0 (canvas.width * 0.016)
  add plan { item, contact, size } = reserve plan (item { bounds = bounds }) issue
    where
    parent = parentOfItem plan item.node
    separation
      | contact = spacing * 0.75
      | Branch _ _ <- search = spacing
      -- Keep enough room for labels on branches deepened by reconnecting
      | otherwise = spacing * 2.0 / toNumber (min 4 (Array.length (graph.path item.node)))
    region = regionFor canvas graph item.node
    rules = { viewport, search, region, margin: inset, spacing: separation }
    children
      | search == Standard Fresh && size > 1 = map (_.bounds >>> _.marker)
        $ Array.filter (\child -> graph.parent child.node == Just item.node) measured
      | otherwise = []
    { marker, label, issue } = placeNode rules plan parent children item
    bounds = Geometry.nodeBounds marker item.bounds.radius label
  movable { item } = case search of
    Standard _ -> true
    Branch child _ -> Array.elem child (graph.path item.node)
  sorted = Array.sortBy order (map priority measured)
  { yes: ordered, no: fixed } = Array.partition movable sorted
  empty = { worst: Clear, issues: 0, boxes: [], lines: [], placed: [] }
  keep plan { item } = reserve plan item Clear
  reserved = foldl keep empty fixed
  finish plan = { worst: plan.worst, issues: plan.issues, layout: map placed measured }
    where
    placed item = fromMaybe item (findNode plan.placed item.node)
