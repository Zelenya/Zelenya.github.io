module Test.Graph.PlacementSpec (runTests) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (all)
import Data.FoldableWithIndex (allWithIndex)
import Data.Maybe (Maybe(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Console (log)
import Graph.Connections (lineage, original, parentOf, reconnect)
import Graph.Geometry (Distance(..), Position(..), axisGap, nodeBounds)
import Graph.Layout (Viewport(..), initialPositions)
import Graph.Model (Node(..), describe)
import Graph.Placement (LayoutIssue(..), LayoutMode(..), moveBranch, placeGraph)
import Graph.Placement as Placement
import Random.LCG (mkSeed)
import Test.Graph.GeometryHelpers (clips, pixels)
import Test.QuickCheck (Result(..), quickCheck', quickCheckGen', (<?>))
import Test.QuickCheck.Gen (Gen, elements, shuffle)

runTests :: Effect Unit
runTests = do
  log "Branch placement preserves Care, separation and visible connections"
  quickCheckGen' 100 branchPlacement
  log "Reconnecting a branch keeps its neighbours still"
  let
    canvas = { width: 1000.0, height: 700.0, viewport: Desktop }
    at node x y = do
      let
        label = { center: Position { x, y: y - 24.0 }, halfWidth: 32.0, halfHeight: 10.0 }
      { node, bounds: nodeBounds (Position { x, y }) 7.0 label }
    fixed = [ at Care 500.0 350.0, at Art 120.0 300.0 ]
    start = fixed <> [ at Design 840.0 300.0, at StiltHouse 900.0 450.0 ]
  quickCheck' 1 case reconnect original { child: Design, parent: Art } of
    Nothing -> Failed "Design should be able to connect to Art"
    Just next -> do
      let
        moved = moveBranch canvas next Design start
      (moved /= start && Array.take (Array.length fixed) moved == fixed)
        <?> "Only Design and its branch should move"
  log "Care shuffles two or three connections within four markers and keeps neighbours still"
  let
    -- These seeds leave room for a third move that would carry a fifth marker
    positions = initialPositions (mkSeed 5) canvas original
    measured = positions <#> \{ node, marker: Position p } -> at node p.x p.y
    before = (placeGraph Fresh canvas original (Pixels 120.0) measured).layout
    result = Placement.shuffle (mkSeed 4) canvas before
    changed node = parentOf result.connections node /= parentOf original node
    count = Array.length (Array.filter changed (map _.node before))
    affected item = Array.any changed (lineage original item.node)
    neighbours = Array.filter (not <<< affected)
  quickCheck' 1
    $ (count == 2 || count == 3)
    && (count == Array.length result.moves)
    && (Array.length (Array.filter affected before) <= 4)
    && (neighbours before == neighbours result.layout)

branchPlacement :: Gen Result
branchPlacement = do
  viewport <- elements $ NEA.cons' Desktop [ Mobile ]
  width <- if viewport == Mobile then pixels 320 520 else pixels 821 1440
  height <- if viewport == Mobile then pixels 1100 1340 else pixels 600 960
  mode <- elements $ NEA.cons' Fresh [ Rebalance ]
  descendants <- elements $ NEA.cons' [] [ [ Writing, Movies, ComicBook, DevTo, DevEx, GitHub ] ]
  nodes <- shuffle $ [ Care, Stories, Engineering ] <> descendants
  let
    center = Position { x: width / 2.0, y: height / 2.0 }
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
    result = placeGraph mode canvas original (Pixels 100.0) measured
    markerFor node = _.bounds.marker <$> Array.find (\entry -> entry.node == node) result.layout
    markers = result.layout <#> \{ bounds } ->
      { center: bounds.marker, halfWidth: bounds.radius, halfHeight: bounds.radius }
    labels = map _.bounds.label result.layout
    boxes = markers <> labels
    separated i box = all (\other -> axisGap box other >= 0.0) $ Array.drop (i + 1) boxes
    visible child = case parentOf original child >>= markerFor, markerFor child of
      Just start, Just end -> do
        let
          misses box = not $ clips { start, end } box
        all misses labels
          && all (\box -> box.center == start || box.center == end || misses box) markers
      _, _ -> child == Care
    failure reason = Failed $ reason <> " at " <> show width <> " × " <> show height
    check
      | map _.node result.layout /= nodes = failure "Nodes changed or reordered"
      | markerFor Care /= Just center = failure "Care moved"
      | result.worst == NoRoom = failure "Ran out of space"
      | not (allWithIndex separated boxes) = failure "Overlapping markers or labels"
      | result.worst == Obscured && Array.null descendants =
        failure "Obscured a direct connection to Care"
      | result.worst == Obscured = Success
      | Just child <- Array.find (not <<< visible) nodes =
        failure $ "Blocked connection to " <> (describe child).key
      | otherwise = Success
  pure check
