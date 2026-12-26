module Test.Graph.NavigationSpec (runTests) where

import Prelude

import Data.Array as Array
import Data.Foldable (all, minimum)
import Data.Maybe (Maybe(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Console (log)
import Graph.Geometry (Position(..))
import Graph.Model (Node(..), describe)
import Graph.Navigation (Arrow(..), nearest)
import Test.Graph.GeometryHelpers (pixels)
import Test.QuickCheck (Result, quickCheckGen', (<?>))
import Test.QuickCheck.Gen (Gen, shuffle)

runTests :: Effect Unit
runTests = do
  log "Arrow focus chooses a nearest marker in its sector or stays at the edge"
  quickCheckGen' 1000 directionalFocus

directionalFocus :: Gen Result
directionalFocus = do
  x <- pixels 0 1440
  y <- pixels 0 980
  -- A small grid exercises ties, coincident markers and exact diagonals.
  points <- for [ Design, Art, Play, GitHub ] \node -> do
    ahead <- pixels (-4) 4
    across <- pixels (-4) 4
    pure { node, ahead, across, squared: ahead * ahead + across * across }
  let
    eligible p = p.ahead > 0.0 && p.ahead >= p.across && p.ahead >= -p.across
    candidates = Array.filter eligible points
    closest = minimum (map _.squared candidates)
    allowed = map _.node $ Array.filter (\p -> Just p.squared == closest) candidates
    origin = { node: Care, marker: Position { x, y } }
    rotate arrow { node, ahead, across } = do
      let
        marker = case arrow of
          Right -> Position { x: x + ahead, y: y + across }
          Down -> Position { x: x - across, y: y + ahead }
          Left -> Position { x: x - ahead, y: y - across }
          Up -> Position { x: x + across, y: y - ahead }
      { node, marker }
  results <- for [ Right, Down, Left, Up ] \arrow -> do
    markers <- shuffle $ Array.cons origin (map (rotate arrow) points)
    pure $ nearest arrow Care markers
  let
    valid = case _ of
      Nothing -> Array.null allowed
      Just node -> Array.elem node allowed
  pure
    $ all valid results
    <?> show { x, y, points: points <#> \p -> p { node = (describe p.node).key } }
