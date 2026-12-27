module Graph.Placement
  ( LayoutMode(..)
  , LayoutIssue(..)
  , LayoutResult
  , placeGraph
  , moveBranch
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
import Data.Foldable (and, any, foldl, foldMap)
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

data Effort = Quick | Thorough
  derive (Eq)

data Search = Standard LayoutMode | Branch Node Effort
  derive (Eq)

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
  Maybe NodeBounds ->
  Array Position ->
  Measured ->
  { marker :: Position, label :: Rectangle, issue :: LayoutIssue }
placeNode { viewport, region, margin, spacing, search }
  { boxes, lines, placed }
  parentBounds
  children
  { node, bounds } = do
  let
    fresh = search == Standard Fresh
    resizing = search == Standard Rebalance
    thoroughLimit = 3400
    { local, clearance, limit } = case search of
      Standard Rebalance -> { local: false, clearance: 2.0, limit: 420 }
      Standard Fresh -> { local: false, clearance: 3.0, limit: 420 }
      Branch _ Quick -> { local: true, clearance: 3.0, limit: 420 }
      Branch _ Thorough -> { local: true, clearance: 2.0, limit: thoroughLimit }
    parent = _.marker <$> parentBounds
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
      Standard Rebalance -> clamp 7.0 freshLabelGap
        (Geometry.axisGap (visible bounds.marker bounds.radius) bounds.label)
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
        (Geometry.distanceBetween bounds.label.center <<< _.center <<< labelAt bounds.marker)
        offsets
    fits inset box@{ center: Position p, halfWidth, halfHeight } = do
      let
        clipped = Contain.project region inset halfWidth halfHeight p.x p.y
        inside = clipped.x == p.x && clipped.y == p.y
      inside && not (Array.any (\other -> Geometry.axisGap box other < clearance) boxes)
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
    crowded marker = do
      let
        Offset u = Geometry.offsetFrom origin marker
        close (Offset v) = abs (u.x * v.y - u.y * v.x) < 0.27 * (u.x * v.x + u.y * v.y)
      Array.any close neighbours
    -- Prefer clear lines, allowing each to pass behind its own parent label
    obstacles = Array.filter
      (\box -> Just box.center /= parent && Just box.center /= (_.label.center <$> parentBounds))
      boxes
    tooShort point =
      fresh && any (\from -> Geometry.distanceBetween from point < Pixels (spacing * 0.53)) parent
    target marker = visible marker targetRadius
    targets = map (target <<< _.bounds.marker) placed
    check best marker = do
      let
        box = dot { center = marker }
        tap = target marker
      if tooShort marker
        || not (fits markerInset box)
        || Array.any (\other -> Geometry.axisGap tap other < 0.0) targets
      then best
      else do
        let
          edge = parent <#> \start -> { start, end: marker }
          covered line = Array.any (hits line) obstacles
          issue
            | blocked box || any covered edge = Obscured
            | any (ambiguous marker) centerMarker = Ambiguous
            | Just link <- edge = case Array.length (Array.filter (Geometry.crosses link) lines) of
              0 -> if crowded marker then Crowded else Clear
              count -> Crossing count
            | otherwise = Clear
          valid label = fits margin label && not (blocked label || any (flip hits label) edge)
          -- If space runs out, allow lines behind labels but never through markers
          hitsMarker line = Array.any (Geometry.intersects 3.0 line) fixed
          coversMarker problem
            | problem == Obscured = any hitsMarker edge
              || Array.any (flip (Geometry.intersects 3.0) (visible marker bounds.radius)) lines
            | otherwise = false
        if issue >= best.issue || coversMarker issue
        then best
        else case Array.find (valid <<< labelAt marker) labels of
          Nothing -> best
          Just offset -> { marker, label: labelAt marker offset, issue }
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
  if node == Care then check fallback bounds.marker else spiral 0 fallback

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
      result = place (Branch child Quick) canvas (branches next) (Pixels spacing) layout
    guard (result.worst == Clear)
    guard (and (Array.zipWith nearby layout result.layout))
    pure { connections: next, layout: result.layout, moves: Array.snoc moves edge }

moveBranch :: Canvas -> Connections -> Node -> Array Measured -> Array Measured
moveBranch canvas connections child measured = do
  let
    spacing = Pixels (branchSpacing canvas measured)
    graph = branches connections
    attempt effort = place (Branch child effort) canvas graph spacing measured
    quick = attempt Quick
    result = if quick.worst == Clear then quick else betterLayout quick (attempt Thorough)
  if result.worst == NoRoom then measured else result.layout

placeGraph :: LayoutMode -> Canvas -> Branches -> Distance -> Array Measured -> LayoutResult
placeGraph mode = place (Standard mode)

place :: Search -> Canvas -> Branches -> Distance -> Array Measured -> LayoutResult
place search canvas@{ viewport } graph (Pixels spacing) measured = do
  let
    contact = inContactGroup graph
    -- Jay's group goes first so we can reserve space around it
    order a b = compare (contact b.node) (contact a.node)
      <> compare (graph.size b.node) (graph.size a.node)
      <> compare b.bounds.label.halfWidth a.bounds.label.halfWidth
    margin = spacing * 0.42
    pad box = box { halfWidth = box.halfWidth + margin, halfHeight = box.halfHeight + margin }
    parentBounds plan parentNode = _.bounds <$> (parentNode >>= findNode plan.placed)
    reserve plan parent item@{ node, bounds } issue = do
      let
        -- On phones the contact group already has its own region
        boxes = if node == Care && viewport == Desktop then map pad plan.boxes else plan.boxes
        edge = parent <#> \b -> { start: b.marker, end: bounds.marker }
      { worst: max issue plan.worst
      , issues: if issue == Clear then plan.issues else plan.issues + 1
      , boxes: [ markerBox node bounds, bounds.label ] <> boxes
      , lines: fromMaybe plan.lines (flip Array.cons plan.lines <$> edge)
      , placed: Array.cons item plan.placed
      }
    inset = if viewport == Mobile then 9.0 else min 28.0 (canvas.width * 0.016)
    add plan item = do
      let
        parent = parentBounds plan (graph.parent item.node)
        separation
          | contact item.node = spacing * 0.75
          | Branch _ _ <- search = spacing
          -- Keep enough room for labels on branches deepened by reconnecting
          | otherwise = spacing * 2.0 / toNumber (min 4 (Array.length (graph.path item.node)))
        region = regionFor canvas graph item.node
        rules = { viewport, search, region, margin: inset, spacing: separation }
        children
          | search == Standard Fresh && graph.size item.node > 1 = map (_.bounds >>> _.marker)
            $ Array.filter (\child -> graph.parent child.node == Just item.node) measured
          | otherwise = []
        { marker, label, issue } = placeNode rules plan parent children item
        bounds = Geometry.nodeBounds marker item.bounds.radius label
      reserve plan parent (item { bounds = bounds }) issue
    movable item = case search of
      Standard _ -> true
      Branch child _ -> Array.elem child (graph.path item.node)
    { yes: ordered, no: fixed } = Array.partition movable (Array.sortBy order measured)
    empty = { worst: Clear, issues: 0, boxes: [], lines: [], placed: [] }
    keep plan item = reserve plan (parentBounds plan (graph.parent item.node)) item Clear
    reserved = foldl keep empty fixed
    result = foldl add reserved ordered
    layout = measured <#> \item -> fromMaybe item (findNode result.placed item.node)
  { worst: result.worst, issues: result.issues, layout }
