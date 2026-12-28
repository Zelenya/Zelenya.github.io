module Exploration.Art (Step, Stroke, steps, wavePath, signature) where

import Prelude

import Data.Array as Array
import Data.Foldable (intercalate)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (pi, sin)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, edges, parentOf)
import Graph.Geometry (Distance(..), Offset(..), Position(..), distanceBetween, offsetFrom)
import Graph.Layout (Measured)
import Graph.Model (Node(..))
import Physics.Spacing (labelPadding)

type Stroke = { from :: Measured, to :: Measured }

type Step = { from :: Node, to :: Node, departure :: Milliseconds, duration :: Milliseconds }

-- Drawing can move away from Art, taking its links with it
steps :: Connections -> Array Step
steps connections = map trace (Array.filter included (edges connections))
  where
  includesDrawing = parentOf connections Drawing == Just Art
  included { parent } = parent == Art || (includesDrawing && parent == Drawing)
  trace { parent, child } =
    { from: parent, to: child, departure: Milliseconds delay, duration: Milliseconds 330.0 }
    where
    delay
      | parent == Drawing = if child == Behance then 680.0 else 440.0
      | child == Drawing = 110.0
      | otherwise = 0.0

-- Taper the wave at both ends so it meets the edge of each marker
wavePath :: Stroke -> String
wavePath { from, to } = "M" <> intercalate "L" (map point (Array.range 0 36))
  where
  Position start = from.bounds.marker
  Offset delta = offsetFrom from.bounds.marker to.bounds.marker
  Pixels length = distanceBetween from.bounds.marker to.bounds.marker
  inset = from.bounds.radius + 2.0
  span = max 0.0 (length - inset - to.bounds.radius - 2.0)
  amplitude = if from.node == Drawing then 3.0 else 9.0
  height = min 0.08 (amplitude / max 1.0 length)

  point i = toString x <> " " <> toString y
    where
    t = toNumber i / 36.0
    along = (inset + t * span) / max 1.0 length
    wave = height * sin (pi * t) * sin (4.0 * pi * t)
    x = start.x + delta.x * along - delta.y * wave
    y = start.y + delta.y * along + delta.x * wave

-- Join the Art marker to the nearer end of the handwritten underline
signature :: Measured -> { curl :: String, start :: String }
signature { bounds: { marker: Position dot, label } } =
  { curl: "M" <> point dot.x dot.y <> "Q" <> point dot.x y <> " " <> point x y
  , start: if fromRight then "-1" else "1"
  }
  where
  Position center = label.center
  fromRight = dot.x > center.x
  width = label.halfWidth - labelPadding
  x = if fromRight then center.x + width else center.x - width
  y = center.y + label.halfHeight - labelPadding + if fromRight then 2.0 else 4.0
  point a b = toString a <> " " <> toString b
