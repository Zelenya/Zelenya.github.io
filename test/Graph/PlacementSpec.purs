module Test.Graph.PlacementSpec (runTests) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all, foldM)
import Data.FoldableWithIndex (allWithIndex)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as String
import Data.Traversable (for)
import Effect (Effect)
import Effect.Console (log)
import Graph.Connections (Connections, lineage, original, parentOf, reconnect)
import Graph.Geometry (Distance(..), Position(..), axisGap, distanceBetween, intersects, nodeBounds)
import Graph.Layout (Canvas, Measured, Viewport(..), branches, initialPositions)
import Graph.Model (Node(..), describe)
import Graph.Model as Model
import Graph.Placement (LayoutIssue(..), LayoutMode(..), moveBranch, placeGraph)
import Graph.Placement as Placement
import Physics.Composition (arrange)
import Random.LCG (Seed, mkSeed)
import Test.Graph.GeometryHelpers (clips, pixels)
import Test.QuickCheck (Result(..), quickCheck', quickCheckGen', (<?>))
import Test.QuickCheck.Gen (Gen, elements, shuffle)

runTests :: Effect Unit
runTests = do
  log "Branch placement preserves Care, separation and visible connections"
  quickCheckGen' 100 branchPlacement

  log "A losing layout returns the complete incumbent, but equal severity can still win"
  let
    place = placeGraph Fresh canvas (branches original) (Pixels 100.0)
    -- Care is fixed outside the canvas, so the first completed node already has NoRoom.
    blocked = [ at Care 0.0 0.0, at Art 120.0 300.0 ]
    full = place blocked
    best = place fixed
    tied = best { worst = NoRoom, issues = full.issues + 1 }
    retry previous =
      Placement.placeCandidate (Just previous) canvas (branches original) (Pixels 100.0) blocked
  quickCheck' 1 $ best.worst < full.worst && retry best == best <?> "Returned a partial layout"
  quickCheck' 1 $ retry tied == full <?> "Discarded a layout with fewer issues"

  log "Reconnecting a branch keeps its neighbours still"
  withEdits [ link Design Art ] \graph -> do
    let
      start = fixed <> [ at Design 840.0 300.0, at StiltHouse 900.0 450.0 ]
      moved = moveBranch canvas graph Design start
    quickCheck' 1 case moved of
      [ care, art, design, _ ]
        | Array.take (Array.length fixed) moved == fixed ->
          distance design art < distance design care <?> "Design should sit closer to Art than Care"
      _ -> Failed "Only Design and its branch should move"

  log "Just Draw lands as previewed, closer to Art and clear of its underline"
  withEdits [ link JustDraw Art ] \graph -> do
    let
      pencil = at JustDraw 120.0 360.0
      nearby = fixed <> [ at Play 120.0 420.0, pencil ]
    quickCheck' 1 case moveBranch canvas graph JustDraw nearby of
      [ _, art, play, draw ]
        | Placement.previewLanding canvas nearby /= Just draw -> Failed "Preview and landing differ"
        | distance draw pencil < Pixels 72.0 -> Failed "The pencil barely moved"
        | distance draw art >= distance draw play -> Failed "The pencil stayed closer to Play"
        | otherwise -> not (intersects 6.0 stroke caption) <?> "The stroke covers Art's underline"
          where
          stroke = { start: art.bounds.marker, end: draw.bounds.marker }
          label@{ center: Position p } = art.bounds.label
          caption =
            label { center = Position (p { y = p.y + 3.5 }), halfHeight = label.halfHeight + 3.5 }
      _ -> Failed "A marker disappeared during the move"

  log "Care shuffles two or three connections within four markers and keeps neighbours still"
  let
    -- These seeds leave room for a third move that would carry a fifth marker
    tree = branches original
    positions = initialPositions (mkSeed 5) canvas tree
    measured = positions <#> \{ node, marker: Position p } -> at node p.x p.y
    before = (placeGraph Fresh canvas tree (Pixels 120.0) measured).layout
  checkShuffle (mkSeed 4) canvas before

  log "Narrow phone layouts fit after reconnecting, rebalancing and rebuilding deep branches"
  let
    phone = { width: 320.0, height: 1280.0, viewport: Mobile }
    seed = mkSeed 1339159399
    center = Position { x: phone.width / 2.0, y: phone.height / 2.0 }
    -- Approximate label widths and allow a second line for the project caption
    measure node = do
      let
        { label, kind } = describe node
        halfWidth = min 48.0 (4.0 * toNumber (String.length label))
        halfHeight
          | Model.Project Model.ComingSoon <- kind = 19.0
          | otherwise = 10.0
      { node, bounds: nodeBounds center 7.0 { center, halfWidth, halfHeight } }
    fresh layoutSeed graph = arrange Fresh layoutSeed phone graph (map measure Model.nodes)
    check graph = quickCheck' 1 <<< checkLayout phone graph Model.nodes false
    markers = map _.bounds.marker
    stable layoutSeed child parent layout = withEdits [ link child parent ] \graph -> do
      let
        moved = moveBranch phone graph child layout
      resized <- arrange Rebalance layoutSeed phone graph moved
      quickCheck' 1 $ markers resized == markers moved <?> "Rebalancing moved a valid branch"
  initial <- fresh seed original
  check original initial
  checkShuffle seed phone initial
  withEdits [ link Writing Care ] \graph -> do
    check graph (moveBranch phone graph Writing initial)
    arrange Rebalance seed phone graph initial >>= check graph
  stable seed Art Play initial
  -- A line behind a label should not trigger a full rebuild
  fresh (mkSeed 2) original >>= stable (mkSeed 2) Engineering Design
  withEdits
    [ link Engineering Gardening
    , link Play Engineering
    , link Art Play
    , link Teaching Drawing
    , link Stories Teaching
    , link FunctionalProgramming Writing
    ]
    \graph -> fresh (mkSeed 2) graph >>= quickCheck' 1 <<< checkLayout phone graph Model.nodes true
  where
  canvas = { width: 1000.0, height: 700.0, viewport: Desktop }
  fixed = [ at Care 500.0 350.0, at Art 120.0 300.0 ]
  at node x y = { node, bounds: nodeBounds (Position { x, y }) 7.0 label }
    where
    label = { center: Position { x, y: y - 24.0 }, halfWidth: 32.0, halfHeight: 10.0 }
  distance a b = distanceBetween a.bounds.marker b.bounds.marker
  link child parent = { child, parent }
  withEdits edits run = case foldM reconnect original edits of
    Nothing -> quickCheck' 1 (Failed "Invalid test reconnection")
    Just graph -> run graph

checkShuffle :: Seed -> Canvas -> Array Measured -> Effect Unit
checkShuffle seed canvas before = do
  let
    { connections, layout, moves } = Placement.shuffle seed canvas before
    changed node = parentOf connections node /= parentOf original node
    count = Array.length (Array.filter (changed <<< _.node) before)
    affected item = Array.any changed (lineage original item.node)
    neighbours = Array.filter (not <<< affected)
    replayed = foldM reconnect original moves
    valid
      | count < 2 || count > 3 = Failed "Expected two or three changed connections"
      | count /= Array.length moves = Failed "Wrong number of announced moves"
      | replayed /= Just connections = Failed "Announced moves do not reproduce the graph"
      | Array.length (Array.filter affected before) > 4 = Failed "Shuffle affected too many markers"
      | neighbours before /= neighbours layout = Failed "Shuffle moved unrelated nodes"
      | otherwise = checkLayout canvas connections (map _.node before) false layout
  quickCheck' 1 valid

branchPlacement :: Gen Result
branchPlacement = do
  viewport <- elements $ NEA.cons' Desktop [ Mobile ]
  width <- if viewport == Mobile then pixels 320 520 else pixels 821 1440
  height <- if viewport == Mobile then pixels 1100 1340 else pixels 600 960
  mode <- elements $ NEA.cons' Fresh [ Rebalance ]
  descendants <- elements $ NEA.cons' [] [ [ Writing, Movies, ComicBook, DevTo, DevEx, GitHub ] ]
  nodes <- shuffle $ [ Care, Stories, Engineering ] <> descendants
  let
    canvas = { width, height, viewport }
  measured <- for nodes \node -> do
    radius <- pixels 5 14
    halfWidth <- pixels 15 65
    halfHeight <- pixels 7 16
    dy <- if node == Care || viewport == Desktop then pure 0.0 else pixels (-80) 80
    let
      marker = Position { x: width / 2.0, y: height / 2.0 + dy }
    pure { node, bounds: nodeBounds marker radius { center: marker, halfWidth, halfHeight } }
  let
    result = placeGraph mode canvas (branches original) (Pixels 100.0) measured
  pure case result.worst of
    NoRoom -> Failed "Ran out of space"
    Obscured
      | Array.null descendants -> Failed "Obscured a direct connection to Care"
    issue -> checkLayout canvas original nodes (issue == Obscured) result.layout

checkLayout :: Canvas -> Connections -> Array Node -> Boolean -> Array Measured -> Result
checkLayout { width, height } graph nodes allowCoveredLabels layout = do
  let
    center = Position { x: width / 2.0, y: height / 2.0 }
    markerFor node = _.bounds.marker <$> Array.find (\entry -> entry.node == node) layout
    markers = layout <#> \{ bounds } ->
      { center: bounds.marker, halfWidth: bounds.radius, halfHeight: bounds.radius }
    targets = map _ { halfWidth = 22.0, halfHeight = 22.0 } markers
    labels = map _.bounds.label layout
    boxes = markers <> labels
    inside { center: Position p, halfWidth, halfHeight } =
      min p.x (width - p.x) >= halfWidth && min p.y (height - p.y) >= halfHeight
    separated items =
      allWithIndex (\i box -> all (\other -> axisGap box other >= 0.0) (Array.drop (i + 1) items))
        items
    visible child = case parentOf graph child >>= markerFor, markerFor child of
      Just start, Just end -> do
        let
          misses box = not $ clips { start, end } box
          clear item = Just item.node == parentOf graph child || misses item.bounds.label
        (allowCoveredLabels || all clear layout)
          && all (\box -> box.center == start || box.center == end || misses box) markers
      _, _ -> child == Care || child == Jay
    failure reason = Failed $ reason <> " at " <> show width <> " × " <> show height
    check
      | map _.node layout /= nodes = failure "Nodes changed or reordered"
      | markerFor Care /= Just center = failure "Care moved"
      | not (all inside (targets <> labels)) = failure "Tap target or label outside the canvas"
      | not (separated targets) = failure "Overlapping tap targets"
      | not (separated boxes) = failure "Overlapping markers or labels"
      | Just child <- Array.find (not <<< visible) nodes =
        failure $ "Blocked connection to " <> (describe child).key
      | otherwise = Success
  check
