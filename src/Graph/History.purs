module Graph.History (History, Direction(..), empty, record, step) where

import Prelude

import Data.List (List(..))
import Data.Maybe (Maybe(..))

data Direction = Undo | Redo
  derive (Eq)

-- The visible drawing is the present. Only completed edits enter the history
type History a = { past :: List a, future :: List a }

empty :: forall a. History a
empty = { past: Nil, future: Nil }

record :: forall a. a -> History a -> History a
record current history = { past: Cons current history.past, future: Nil }

step :: forall a. Direction -> a -> History a -> Maybe { value :: a, history :: History a }
step direction current { past, future } = case direction, past, future of
  Undo, Nil, _ -> Nothing
  Undo, Cons value rest, _ -> Just { value, history: { past: rest, future: Cons current future } }
  Redo, _, Nil -> Nothing
  Redo, _, Cons value rest -> Just { value, history: { past: Cons current past, future: rest } }
