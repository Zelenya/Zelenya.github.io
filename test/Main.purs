module Test.Main (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, for_)
import Data.Maybe (Maybe(..), isNothing)
import Effect (Effect)
import Effect.Console (log)
import Graph (Node(..), alternativeConnections, createsCycle, describe, mainConnections, nodes)
import Layout (desktop, mobile)
import Test.Assert (assert', assertEqual)

main :: Effect Unit
main = do
  let
    parentOf = _.mainParent <<< describe
    keys = map (_.key <<< describe) nodes
    roots = Array.filter (isNothing <<< parentOf) nodes
    connections = mainConnections <> alternativeConnections
    mainChildren = map _.child mainConnections
    contactGroup = [ Jay, Email, LinkedIn, CV ]
    inContactGroup node = Array.elem node contactGroup
    sameGroup { parent, child } = inContactGroup parent == inContactGroup child
    known { parent, child } = Array.elem parent nodes && Array.elem child nodes

  assertEqual { expected: 29, actual: Array.length nodes }
  assert' "Node keys are unique" $ Array.nubEq keys == keys
  assert' "Only Care and Jay are roots" $ roots == [ Care, Jay ]
  assertEqual { expected: 27, actual: Array.length mainConnections }
  assertEqual { expected: 65, actual: Array.length alternativeConnections }
  assert' "Each non-root node has exactly one main connection" $
    mainChildren == Array.filter (\node -> not (Array.elem node roots)) nodes
  assert' "All endpoints exist" $ all known connections
  assert' "Main and alternative connections are distinct" $
    Array.nubEq connections == connections
  assert' "No main connection or single alternative creates a cycle" $
    all (not <<< createsCycle parentOf) connections

  let children parent = map _.child $ Array.filter (\c -> c.parent == parent) mainConnections
  assert' "Care anchors four branches" $ children Care == [ Design, Gardening, Play, Engineering ]
  assert' "Jay connects to the three contact links" $ children Jay == [ Email, LinkedIn, CV ]
  assert' "No main or alternative connection joins the two groups" $ all sameGroup connections
  assert' "The books stay on their original branches" $
    parentOf AlphabetBook == Just FunctionalProgramming && parentOf ComicBook == Just Illustration
  assert' "Only the non-root nodes in Care's tree have alternative connections" $
    Array.nubEq (map _.child alternativeConnections) == Array.filter (not <<< inContactGroup) mainChildren
  assert' "Gardening can connect to Play" $
    Array.elem { child: Gardening, parent: Play } alternativeConnections
  assert' "A node cannot join itself" $ createsCycle parentOf { child: Play, parent: Play }
  assert' "Reject a descendant several levels down" $
    createsCycle parentOf { child: Engineering, parent: YouTube }
  let afterMove n = if n == Gardening then Just Play else parentOf n
  assert' "Connecting Play back to Gardening would create a cycle" $
    createsCycle afterMove { child: Play, parent: Gardening }

  for_ [ desktop, mobile ] \layout -> do
    let
      center = (layout.target Care).position
      inside n =
        let p = (layout.target n).position
        in p.x > 0.0 && p.x < layout.width && p.y > 0.0 && p.y < layout.height
    assert' "Care is centered" $ center.x == layout.width / 2.0 && center.y == layout.height / 2.0
    assert' "All nodes are inside the composition" $ all inside nodes
  log "Graph and layout checks passed."
