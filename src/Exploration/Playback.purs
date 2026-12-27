module Exploration.Playback (Controls, create) where

import Prelude

import Browser.Feedback (setClass)
import Browser.View (View, setStyle)
import Data.Array as Array
import Data.Foldable (foldl, for_, intercalate)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Timer as Timer
import Effect.Uncurried (EffectFn2, runEffectFn2)
import Exploration.Art as Art
import Exploration.Play as Play
import Graph.Geometry (Distance(..), Position(..))
import Graph.Layout (Measured)
import Graph.Model (Node(..), describe, findNode)
import Web.DOM.Document as Document
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..))
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.Window as Window

foreign import scrollByImpl :: EffectFn2 Number String Unit

type Controls = { art :: Effect Unit, play :: Effect Unit, cancel :: Effect Unit }

-- Keep the branch in view with 12px of space, centering it if it cannot fit
scrollOffset :: { top :: Number, height :: Number } -> Array Measured -> Distance
scrollOffset viewport group =
  Pixels $ if top < overflow then (top + overflow) / 2.0 else clamp overflow top 0.0
  where
  include range { bounds } =
    { top: min range.top (y - halfHeight - 12.0), bottom: max range.bottom (y + halfHeight + 12.0) }
    where
    { center: Position p, halfHeight } = bounds.footprint
    y = p.y + viewport.top
  { top, bottom } = foldl include { top: viewport.height, bottom: 0.0 } group
  overflow = bottom - viewport.height

-- Each view owns one active exploration. Replay, drag and layout changes all dismiss it
create :: View -> Effect Controls
create view = do
  win <- window
  document <- HTMLDocument.toDocument <$> Window.document win
  active <- Ref.new Nothing
  let
    session = { win, document, active }
  art <- prepare session artBranch
  play <- prepare session playBranch
  pure { art, play, cancel: cancel active }
  where
  { canvas, svg, drawing: { connections, bounds } } = view
  reduced = view.environment.reduced

  artBranch =
    { root: Art
    , steps: Art.steps connections
    , draw: Art.wavePath
    , pathClass: "art-ink"
    , caption: "Art connects to "
    , duration: 2200
    }
  playBranch =
    { root: Play
    , steps: Play.steps connections
    , draw: Play.ballPath view.drawing.canvas bounds
    , pathClass: "play-ball"
    , caption: "Play bounces through "
    , duration: 1450
    }

  cancel active = Ref.read active >>= flip for_ \{ timer, clear } -> do
    Timer.clearTimeout timer
    clear
    Ref.write Nothing active

  frame win group = do
    area <- Element.getBoundingClientRect canvas
    height <- toNumber <$> Window.innerHeight win
    let
      Pixels dy = scrollOffset { top: area.top, height } group
    when (abs dy > 1.0) $ runEffectFn2 scrollByImpl dy (if reduced then "instant" else "smooth")

  prepare { win, document, active } branch@{ root, steps, duration, caption } =
    start <$> for strokes (preparePath document branch)
    where
    { key, label } = describe root
    targets = Array.filter (\node -> node /= root && node /= Care) (map _.to steps)
    members = [ root, Care ] <> targets
    group = Array.mapMaybe (findNode bounds) members
    items = Array.mapMaybe view.itemFor members
    lines = Array.mapMaybe view.lineFor members
    labels = intercalate ", " (map (_.label <<< describe) targets)
    message = if Array.null targets then label else caption <> labels
    strokes = if reduced then [] else Array.mapMaybe stroke steps
    stroke step = ado
      from <- findNode bounds step.from
      to <- findNode bounds step.to
      in { step, from, to }

    start paths = do
      cancel active
      frame win group
      highlight paths true
      view.announce message
      -- Paths wait for moving nodes to settle before the first frame
      moving <- Element.matches (QuerySelector ".moving") canvas
      timer <- Timer.setTimeout (if moving then 2600 else duration) (cancel active)
      Ref.write (Just { timer, clear: highlight paths false }) active

    highlight paths enabled = do
      setClass canvas ("exploring-" <> key) enabled
      for_ items \item -> setClass item "explored-node" enabled
      for_ lines \line -> setClass line "explored-edge" enabled
      for_ paths \path ->
        (if enabled then DOM.appendChild else DOM.removeChild) path (Element.toNode svg)

  preparePath document { draw, pathClass, root } { step, from, to } = do
    path <- Document.createElementNS (Element.namespaceURI svg) "path" document
    Element.setAttribute "class" pathClass path
    Element.setAttribute "pathLength" "1" path
    Element.setAttribute "d" (draw { from, to }) path
    setStyle path "animation-delay" (time step.departure)
    when (root == Play) $ setStyle path "animation-duration" (time step.duration)
    for_ (view.itemFor step.to) \item ->
      setStyle item arrival (time (step.departure <> step.duration))
    pure (Element.toNode path)
    where
    arrival = "--" <> (describe root).key <> "-arrival"
    time :: Milliseconds -> String
    time (Milliseconds ms) = toString ms <> "ms"
