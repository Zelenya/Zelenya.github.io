module Test.Main (main) where

import Prelude

import Effect (Effect)
import Test.Graph.ConnectionsSpec as ConnectionsSpec
import Test.Graph.GeometrySpec as GeometrySpec
import Test.Graph.NavigationSpec as NavigationSpec
import Test.Graph.PlacementSpec as PlacementSpec
import Test.Physics.SimulationSpec as SimulationSpec

main :: Effect Unit
main = do
  ConnectionsSpec.runTests
  GeometrySpec.runTests
  NavigationSpec.runTests
  PlacementSpec.runTests
  SimulationSpec.runTests
