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
import Data.Maybe (Maybe(..), maybe)
import Data.Traversable (mapAccumL)
import Graph.Model (Connection, Node, alternativeParents, describe, nodes)
import Random.LCG (Seed, lcgNext, unSeed)

-- Only exceptions to the authored graph live here
newtype Connections = Connections (Array Connection)
  derive (Eq)

original :: Connections
original = Connections []

parentOf :: Connections -> Node -> Maybe Node
parentOf (Connections changes) node = case Array.find (_.child >>> eq node) changes of
  Just edge -> Just edge.parent
  Nothing -> (describe node).mainParent

edges :: Connections -> Array Connection
edges graph = Array.mapMaybe (\child -> { child, parent: _ } <$> parentOf graph child) nodes

lineage :: Connections -> Node -> Array Node
lineage graph node = Array.cons node (maybe [] (lineage graph) (parentOf graph node))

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
reconnect graph@(Connections changes) edge@{ child, parent } = do
  guard (Array.elem parent (availableParents graph child))
  pure (Connections next)
  where
  next = if (describe child).mainParent == Just parent then rest else Array.cons edge rest
  rest = Array.filter (\c -> c.child /= child) changes

-- A node with no grandchildren is a leaf or a parent of leaves
shuffleCandidates :: Array Connection
shuffleCandidates = do
  { child } <- authored
  guard (Array.notElem child grandparents)
  availableParents original child <#> \parent -> { child, parent }
  where
  authored = edges original
  grandparents = Array.mapMaybe (parentOf original <<< _.parent) authored

seededOrder :: forall a. Seed -> Array a -> { order :: Array a, next :: Seed }
seededOrder seed items = { order: map _.item (Array.sortWith _.rank value), next: accum }
  where
  rank current item = { accum: lcgNext current, value: { item, rank: current } }
  { value, accum } = mapAccumL rank seed items

shuffleOptions :: Seed -> { count :: Int, candidates :: Array Connection }
shuffleOptions seed = { count: 2 + unSeed next `mod` 2, candidates: order }
  where
  { order, next } = seededOrder seed shuffleCandidates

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
