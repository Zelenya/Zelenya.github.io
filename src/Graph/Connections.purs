module Graph.Connections
  ( Connections
  , original
  , edges
  , parentOf
  , lineage
  , availableParents
  , reconnect
  , shuffleOptions
  , Direction(..)
  , cycleParent
  )
  where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.Traversable (mapAccumL)
import Graph.Model (Connection, Node, alternativeParents, describe, nodes)
import Random.LCG (Seed, lcgNext, unSeed)

-- Only exceptions to the authored graph live here
newtype Connections = Connections (Array Connection)
  derive (Eq)

original :: Connections
original = Connections []

parentOf :: Connections -> Node -> Maybe Node
parentOf (Connections changes) node = case Array.find (\c -> c.child == node) changes of
  Just change -> Just change.parent
  Nothing -> (describe node).mainParent

edges :: Connections -> Array Connection
edges graph = Array.mapMaybe edge nodes
  where
  edge child = parentOf graph child <#> \parent -> { child, parent }

lineage :: Connections -> Node -> Array Node
lineage connections node = Array.cons node case parentOf connections node of
  Nothing -> []
  Just parent -> lineage connections parent

possibleParents :: Node -> Array Node
possibleParents node = Array.fromFoldable (describe node).mainParent <> alternativeParents node

availableParents :: Connections -> Node -> Array Node
availableParents connections child = Array.filter allowed (possibleParents child)
  where
  current = parentOf connections child
  allowed parent = current /= Just parent && not (Array.elem child (lineage connections parent))

reconnect :: Connections -> Connection -> Maybe Connections
reconnect connections@(Connections changes) edge@{ child, parent }
  | not (Array.elem parent (availableParents connections child)) = Nothing
  | otherwise = do
    let
      remaining = Array.filter (\c -> c.child /= child) changes
    Just
      $ Connections
      $ if (describe child).mainParent == Just parent then remaining else Array.cons edge remaining

-- A node with no grandchildren is a leaf or a parent of leaves
shuffleCandidates :: Array Connection
shuffleCandidates = do
  let
    authored = edges original
    grandparents = Array.mapMaybe (parentOf original <<< _.parent) authored
  { child } <- authored
  guard (not (Array.elem child grandparents))
  availableParents original child <#> \parent -> { child, parent }

shuffleOptions :: Seed -> { count :: Int, candidates :: Array Connection }
shuffleOptions seed = do
  let
    rank current edge = { accum: lcgNext current, value: { edge, rank: current } }
    { value, accum } = mapAccumL rank seed shuffleCandidates
  { count: 2 + unSeed accum `mod` 2, candidates: map _.edge (Array.sortWith _.rank value) }

data Direction = Previous | Next

cycleParent :: Connections -> Node -> Direction -> Maybe Node
cycleParent connections node direction = do
  current <- parentOf connections node
  let
    ordered = case direction of
      Next -> possibleParents node
      Previous -> Array.reverse (possibleParents node)
    split = Array.span (_ /= current) ordered
    available = availableParents connections node
  Array.find (flip Array.elem available) (split.rest <> split.init)
