module Test.Graph.ConnectionsSpec (runTests) where

import Prelude

import Data.Array as Array
import Data.Array.NonEmpty as NEA
import Data.Foldable (foldM)
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Console (log)
import Graph.Connections (Connections, availableParents, lineage, original, parentOf, reconnect)
import Graph.Model (Connection, Node, alternativeParents, describe, nodes)
import Test.QuickCheck (Result(..), quickCheckGen', (<?>))
import Test.QuickCheck.Gen (Gen, chooseInt, elements)

runTests :: Effect Unit
runTests = do
  log "Every legal parent is available and each reconnection changes only one edge"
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
      | remaining == 0 -> do
        let
          restored = foldM reconnect graph undo == Just original
        pure $ restored <?> "Undo did not restore the original graph"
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
