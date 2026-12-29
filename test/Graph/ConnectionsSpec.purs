module Test.Graph.ConnectionsSpec (runTests) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Enum.Generic (genericToEnum)
import Data.Foldable (all, foldM)
import Data.Maybe (Maybe(..), isNothing)
import Effect (Effect)
import Effect.Console (log)
import Graph.Connections
  (Connections, availableParents, edges, lineage, original, parentOf, reconnect)
import Graph.Model (Connection, Node(..), alternativeParents, describe, nodes)
import Test.QuickCheck (Result(..), quickCheck', quickCheckGen', (<?>))
import Test.QuickCheck.Gen (Gen, chooseInt, elements)

runTests :: Effect Unit
runTests = do
  log "The authored graph has unique keys and two rooted trees"
  let
    keys = map (_.key <<< describe) nodes
    -- Generic enumeration stays in the test bundle
    constructors = Array.mapMaybe toNode (Array.range 0 (Array.length nodes))
    toNode :: Int -> Maybe Node
    toNode = genericToEnum
    roots = Array.filter (isNothing <<< _.mainParent <<< describe) nodes
    -- Check for cycles independently of the lineage function under test
    rooted seen node
      | Array.elem node seen || not (known node) = false
      | otherwise = case (describe node).mainParent of
        Nothing -> true
        Just parent -> rooted (Array.cons node seen) parent
    known node = Array.elem node nodes
    valid
      | nodes /= constructors = Failed "Paint order must include every node in declaration order"
      | Array.nub keys /= keys = Failed "Duplicate node keys"
      | roots /= [ Care, Jay ] = Failed "Unexpected roots"
      | not (all (rooted []) nodes) = Failed "Cycle or missing parent"
      | not (all known (nodes >>= alternativeParents)) = Failed "Missing alternative parent"
      | otherwise = Success
  quickCheck' 1 valid
  log "Reconnections reject cycles and disallowed parents"
  let
    rejected child parent = isNothing (reconnect original { child, parent })
  quickCheck' 1 $ rejected Stories Writing && rejected Email Care <?> "Accepted an invalid parent"
  log "Every legal parent is available and edits change one edge without reordering children"
  quickCheckGen' 200 do
    count <- chooseInt 1 20
    applyEdits count original []

-- A new parent must reach the same root without passing through the child
legalParents :: Connections -> Node -> Array Node
legalParents graph child = Array.filter legal candidates
  where
  candidates = Array.fromFoldable (describe child).mainParent <> alternativeParents child
  root = Array.last $ lineage original child
  legal parent = do
    let
      path = lineage graph parent
    Just parent /= parentOf graph child && not (Array.elem child path) && Array.last path == root

authoredChildren :: Array Node
authoredChildren = Array.filter (\node -> (describe node).mainParent /= Nothing) nodes

applyEdits :: Int -> Connections -> Array Connection -> Gen Result
applyEdits remaining graph undo = do
  let
    options = nodes <#> \child ->
      { child, expected: legalParents graph child, actual: availableParents graph child }
    byKey = Array.sortWith (_.key <<< describe)
    mismatch { expected, actual } = byKey expected /= byKey actual
    keys = map (_.key <<< describe)
    edits = options >>= \{ child, expected } -> expected <#> \parent -> { child, parent }
  case Array.find mismatch options, NEA.fromArray edits of
    Just { child, expected, actual }, _ -> do
      let
        parents = { child: (describe child).key, expected: keys expected, actual: keys actual }
      pure $ Failed $ "Unexpected parents " <> show parents
    Nothing, _
      | map _.child (edges graph) /= authoredChildren ->
        pure $ Failed "Connection children no longer match the authored SVG line order"
      | remaining == 0 -> pure
        $ foldM reconnect graph undo
        == Just original
        <?> "Undo did not restore the original graph"
    Nothing, Nothing -> pure $ Failed "No legal connections"
    Nothing, Just choices -> do
      edit@{ child, parent } <- elements choices
      let
        expectedParent node = if node == child then Just parent else parentOf graph node
        move = (describe child).key <> " -> " <> (describe parent).key
      case parentOf graph child, reconnect graph edit of
        Just previous, Just next
          | Just node <- Array.find (\n -> parentOf next n /= expectedParent n) nodes ->
            pure $ Failed $ "Wrong parent for " <> (describe node).key <> " after " <> move
          | otherwise ->
            applyEdits (remaining - 1) next (Array.cons { child, parent: previous } undo)
        _, _ -> pure $ Failed $ "Rejected legal connection " <> move
