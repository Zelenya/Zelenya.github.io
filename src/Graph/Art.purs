module Graph.Art (Stroke, strokes, wavePath, departure, scrollOffset) where

import Prelude

import Control.Alternative (guard)
import Data.Array as Array
import Data.Foldable (foldl, intercalate)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (pi, sin)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Graph.Connections (Connections, edges, parentOf)
import Graph.Geometry (Distance(..), Offset(..), Position(..), distanceBetween, offsetFrom)
import Graph.Layout (Measured)
import Graph.Model (Node(..), findNode)

type Stroke = { from :: Measured, to :: Measured }

-- Drawing can move away from Art, taking its links with it.
strokes :: Connections -> Array Measured -> Array Stroke
strokes connections bounds = Array.mapMaybe trace (edges connections)
  where
  includesDrawing = parentOf connections Drawing == Just Art
  trace { parent, child } = do
    guard (parent == Art || (includesDrawing && parent == Drawing))
    from <- findNode bounds parent
    to <- findNode bounds child
    pure { from, to }

departure :: Stroke -> Milliseconds
departure { from, to }
  | from.node == Drawing = Milliseconds (if to.node == Behance then 680.0 else 440.0)
  | to.node == Drawing = Milliseconds 110.0
  | otherwise = mempty

-- Taper the wave at both ends so it meets the edge of each marker.
wavePath :: Stroke -> String
wavePath { from, to } = do
  let
    Position start = from.bounds.marker
    Offset delta = offsetFrom from.bounds.marker to.bounds.marker
    Pixels length = distanceBetween from.bounds.marker to.bounds.marker
    inset = from.bounds.radius + 2.0
    span = max 0.0 (length - inset - to.bounds.radius - 2.0)
    amplitude = if from.node == Drawing then 3.0 else 9.0
    height = min 0.08 (amplitude / max 1.0 length)
    point i = do
      let
        t = toNumber i / 36.0
        along = (inset + t * span) / max 1.0 length
        wave = height * sin (pi * t) * sin (4.0 * pi * t)
        x = start.x + delta.x * along - delta.y * wave
        y = start.y + delta.y * along + delta.x * wave
      toString x <> " " <> toString y
  "M" <> intercalate "L" (map point (Array.range 0 36))

-- Keep the branch in view with 12px of space, centering it if it cannot fit.
scrollOffset :: { top :: Number, height :: Number } -> Array Measured -> Distance
scrollOffset viewport group = do
  let
    include range { bounds: { footprint: { center: Position p, halfHeight } } } = do
      let
        y = p.y + viewport.top
      { top: min range.top (y - halfHeight - 12.0)
      , bottom: max range.bottom (y + halfHeight + 12.0)
      }
    { top, bottom } = foldl include { top: viewport.height, bottom: 0.0 } group
    overflow = bottom - viewport.height
  Pixels $ if top < overflow then (top + overflow) / 2.0 else clamp overflow top 0.0
