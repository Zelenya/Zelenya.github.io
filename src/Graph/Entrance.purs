module Graph.Entrance (plan) where

import Prelude

import Data.Foldable (foldMap)
import Data.Maybe (fromMaybe)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (lineage, original, parentOf)
import Graph.Geometry (Distance(..), Offset(..), Position, distance, limit, offsetFrom, scale)
import Graph.Model (Node(..), findNode)

type Endpoint r = { node :: Node, marker :: Position | r }

plan ::
  forall r.
  Array (Endpoint r) ->
  Endpoint r ->
  Endpoint r ->
  { drift :: Offset, departure :: Milliseconds, duration :: Milliseconds }
plan endpoints source target =
  { drift: limit (Pixels 10.0) (scale (-0.09) direction)
  , departure: segment.stagger <> foldMap travel (lineage original source.node)
  , duration: segment.duration
  }
  where
  direction = offsetFrom source.marker target.marker
  segment = pace source.node direction
  marker node = _.marker <$> findNode endpoints node
  travel child = fromMaybe mempty do
    ancestor <- parentOf original child
    from <- marker ancestor
    to <- marker child
    let
      { stagger, duration: Milliseconds ms } = pace ancestor (offsetFrom from to)
    -- Overlap the strokes so the motion flows through each junction
    pure (stagger <> Milliseconds (ms * 0.75))

  pace parent movement@(Offset delta) = do
    let
      Pixels length = distance movement
      stagger = if parent == Care then 45.0 * (1.0 + delta.y / max 1.0 length) else 0.0
    { stagger: Milliseconds stagger, duration: Milliseconds (min 170.0 (70.0 + length * 0.36)) }
