module Test.Graph.GeometrySpec (runTests) where

import Prelude

import Effect (Effect)
import Effect.Console (log)
import Graph.Geometry (Position(..), intersects)
import Test.Graph.GeometryHelpers (clips, pixels)
import Test.QuickCheck (Result, quickCheckGen', (<?>))
import Test.QuickCheck.Gen (Gen)

runTests :: Effect Unit
runTests = do
  log "Padded segment intersection agrees with independent clipping"
  quickCheckGen' 2000 lineHitsBox

point :: Gen Position
point = ado
  x <- pixels (-100) 100
  y <- pixels (-100) 100
  in Position { x, y }

lineHitsBox :: Gen Result
lineHitsBox = do
  start@(Position a) <- point
  end@(Position b) <- point
  center@(Position c) <- point
  halfWidth <- pixels 0 60
  halfHeight <- pixels 0 40
  padding <- pixels 0 8
  let
    line = { start, end }
    box = { center, halfWidth, halfHeight }
    expanded = { center, halfWidth: halfWidth + padding, halfHeight: halfHeight + padding }
    agrees = intersects padding line box == clips line expanded
  pure $ agrees <?> show { start: a, end: b, center: c, halfWidth, halfHeight, padding }
