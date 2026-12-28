module Test.Physics.SimulationSpec (runTests) where

import Prelude

import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Console (log)
import Graph.Connections (original)
import Graph.Geometry (Offset(..), Position(..), nodeBounds)
import Graph.Layout (Viewport(..))
import Graph.Model (Node(..))
import Physics.Simulation as Sim
import Test.QuickCheck (quickCheck', (<?>))

runTests :: Effect Unit
runTests = do
  log "Replaying a drag from the same world starts with fresh particles"
  let
    environment = { width: 960.0, height: 640.0, gutter: 0.0, viewport: Desktop, reduced: false }
    at node x y = { node, bounds: nodeBounds center 7.0 label }
      where
      center = Position { x, y }
      label = { center, halfWidth: 32.0, halfHeight: 10.0 }
    world = Sim.prepare environment
      [ at Stories 400.0 300.0, at Movies 510.0 260.0, at ComicBook 520.0 340.0 ]
    frame = Milliseconds 16.0
    drag = Sim.drag (Sim.grab original Stories world)
      { now: frame, elapsed: Just frame, pointer: Offset { x: 70.0, y: 20.0 }, target: Nothing }
  first <- drag
  replay <- drag
  quickCheck' 1 $ Sim.placements first == Sim.placements replay <?> "Drag reused mutated particles"
