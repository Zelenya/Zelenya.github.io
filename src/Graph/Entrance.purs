module Graph.Entrance (Timing(..), Segment, plan) where

import Prelude

import Data.Foldable (foldMap)
import Data.Maybe (Maybe, fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (lineage, original, parentOf)
import Graph.Geometry (Distance(..), Offset(..), Position, distance, limit, offsetFrom, scale)
import Graph.Model (Node(..))

data Timing = WithGreeting | Branch { departure :: Milliseconds, arrival :: Milliseconds }
  derive (Eq)

type Segment = { start :: Position, drift :: Offset, duration :: Milliseconds, timing :: Timing }

plan :: (Node -> Maybe Position) -> Node -> Position -> Maybe Segment
plan marker parent target = do
  start <- marker parent
  let
    direction = offsetFrom start target
    { stagger, duration } = pace parent direction
    drift = limit (Pixels 10.0) (scale (-0.09) direction)
    timing
      | parent == Jay = WithGreeting
      | otherwise = do
        let
          departure = stagger <> foldMap travel (lineage original parent)
        Branch { departure, arrival: departure <> duration }
  pure { start, drift, duration, timing }
  where
  travel child = fromMaybe mempty do
    ancestor <- parentOf original child
    from <- marker ancestor
    to <- marker child
    let
      { stagger, duration: Milliseconds ms } = pace ancestor (offsetFrom from to)
    -- Overlap the strokes so the motion flows through each junction
    pure (stagger <> Milliseconds (ms * 0.75))

  pace source direction@(Offset delta) = do
    let
      Pixels length = distance direction
      stagger = if source == Care then 45.0 * (1.0 + delta.y / max 1.0 length) else 0.0
    { stagger: Milliseconds stagger, duration: Milliseconds (min 170.0 (70.0 + length * 0.36)) }
