module Graph.Connections
  ( Connections
  , original
  , edges
  , parentOf
  , lineage
  , belongsToBranch
  , availableParents
  , reconnect
  , shuffleOptions
  , seededOrder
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

belongsToBranch :: Connections -> Node -> Node -> Boolean
belongsToBranch connections root node = Array.elem root (lineage connections node)

possibleParents :: Node -> Array Node
possibleParents node = Array.fromFoldable (describe node).mainParent <> alternativeParents node

availableParents :: Connections -> Node -> Array Node
availableParents connections child = Array.filter allowed (possibleParents child)
  where
  current = parentOf connections child
  allowed parent = current /= Just parent && not (belongsToBranch connections child parent)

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

seededOrder :: forall a. Seed -> Array a -> { order :: Array a, next :: Seed }
seededOrder seed items = do
  let
    rank current item = { accum: lcgNext current, value: { item, rank: current } }
    { value, accum } = mapAccumL rank seed items
  { order: map _.item (Array.sortWith _.rank value), next: accum }

shuffleOptions :: Seed -> { count :: Int, candidates :: Array Connection }
shuffleOptions seed = do
  let
    { order, next } = seededOrder seed shuffleCandidates
  { count: 2 + unSeed next `mod` 2, candidates: order }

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
