module Physics.Composition (arrange) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (null, notNull)
import Effect (Effect)
import Exploration.Paths as Paths
import Graph.Connections (Connections, original)
import Graph.Geometry (Distance(..), Position(..))
import Graph.Layout (Branches, Canvas, Measured, branches, initialPositions)
import Graph.Model (findNode, Node(..))
import Graph.Placement
  (LayoutIssue(..), LayoutMode(..), betterLayout, branchSpacing, placeCandidate, placeGraph)
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Forces.Random as Random
import Hylograph.Forces.Tick as Tick
import Hylograph.Transition.Tick (easeInQuad)
import Random.LCG (Seed, lcgNext)

arrange :: LayoutMode -> Seed -> Canvas -> Connections -> Array Measured -> Effect (Array Measured)
arrange mode seed canvas connections measured = case mode of
  Fresh -> tryLayout Nothing seed >>= findBestLayout 1 (lcgNext seed)
  -- Keep an edited layout on small resizes as long as every node still fits
  Rebalance -> if scaled.worst < rebuildAt then pure scaled.layout else findBestLayout 0 seed scaled
    where
    scaled = placeGraph Rebalance canvas graph spacing measured
    rebuildAt = if connections == original then Ambiguous else NoRoom
  where
  spacing = Pixels (branchSpacing canvas measured)
  graph = branches connections
  tryLayout previous candidateSeed = do
    settled <- settle canvas graph spacing measured candidateSeed
    let
      result = placeCandidate previous canvas graph spacing settled
    pure $ if crowded result then result { worst = Crowded } else result
  crowded result =
    result.worst == Clear && connections == original && not (Paths.hasRoom canvas result.layout)
  findBestLayout tried candidateSeed best
    | best.worst /= Clear && tried < 24 = do
      result <- tryLayout (Just best) candidateSeed
      findBestLayout (tried + 1) (lcgNext candidateSeed) (betterLayout best result)
    | otherwise = pure best.layout

settle :: Canvas -> Branches -> Distance -> Array Measured -> Seed -> Effect (Array Measured)
settle canvas graph (Pixels spacing) measured seed = do
  random <- Random.lcg
  let
    initial = initialPositions seed canvas graph
    particle { node, bounds } = { x, y, vx: 0.0, vy: 0.0, fx: pin x, fy: pin y, node, bounds }
      where
      Position { x, y } = fromMaybe bounds.marker $ _.marker <$> findNode initial node
      pin = if node == Care || node == Jay then notNull else const null
    -- The forces update this private array in place.
    particles = map particle measured
    charge =
      ManyBody.defaultConfig
        { strength = const (-0.024 * spacing * spacing), distanceMin = 25.0, theta = 0.0 }
    repel = ManyBody.initialize charge random particles
    steps = 10
    settled p = { node: p.node, bounds: p.bounds { marker = Position { x: p.x, y: p.y } } }
  for_ (Array.range steps 1) \step -> do
    ManyBody.apply repel (easeInQuad (toNumber step / toNumber steps))
    Tick.integrate 0.55 particles
  pure $ map settled particles
