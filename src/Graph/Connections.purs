module Graph.Connections
  ( Connections
  , original
  , parentOf
  , lineage
  , availableParents
  , reconnect
  , Direction(..)
  , cycleParent
  )
  where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Graph.Model (Connection, Node, alternativeParents, createsCycle, describe)

-- Only exceptions to the authored graph live here
newtype Connections = Connections (Array Connection)
  derive (Eq)

original :: Connections
original = Connections []

parentOf :: Connections -> Node -> Maybe Node
parentOf (Connections changes) node = case Array.find (\c -> c.child == node) changes of
  Just change -> Just change.parent
  Nothing -> (describe node).mainParent

lineage :: Connections -> Node -> Array Node
lineage connections node = Array.cons node case parentOf connections node of
  Nothing -> []
  Just parent -> lineage connections parent

possibleParents :: Node -> Array Node
possibleParents node = Array.fromFoldable (describe node).mainParent <> alternativeParents node

availableParents :: Connections -> Node -> Array Node
availableParents connections child = Array.filter allowed (possibleParents child)
  where
  current = parentOf connections
  allowed parent = current child /= Just parent && not (createsCycle current { child, parent })

reconnect :: Connections -> Connection -> Maybe Connections
reconnect connections@(Connections changes) edge@{ child, parent }
  | not (Array.elem parent (availableParents connections child)) = Nothing
  | otherwise =
    let
      remaining = Array.filter (\c -> c.child /= child) changes
    in
      Just
        $ Connections
        $ if (describe child).mainParent == Just parent
          then remaining
          else Array.cons edge remaining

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
