module Exploration.Playback (Controls, create) where

import Prelude

import Browser.Page (Cleanup, bindings, clear, itemFor, lineFor, schedule, setClass)
import Browser.View (View, setStyle)
import Data.Array as Array
import Data.Foldable (foldl, for_, intercalate)
import Data.Int (round, toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn2, runEffectFn2)
import Exploration.Paths as Paths
import Graph.Connections (availableParents, parentOf)
import Graph.Geometry (Distance(..), Position(..), distanceBetween)
import Graph.Layout (Measured)
import Graph.Model (Node(..), describe, findNode)
import Web.DOM.Document as Document
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..))
import Web.HTML.Window as Window

foreign import scrollByImpl :: EffectFn2 Number String Unit

type Controls =
  { art :: Effect Unit
  , play :: Effect Unit
  , inviting :: Effect Boolean
  , departure :: Effect (Maybe Position)
  , fly :: Position -> Effect Unit
  , cancel :: Effect Unit
  }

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
create :: Window.Window -> Document.Document -> View -> Effect Controls
create win document view = do
  active <- Ref.new (pure unit)
  setClass canvas "art-connected" joined
  unless joined $ setClass canvas "art-explored" false
  art <- prepare active Art (Paths.artSteps connections) Paths.wavePath
  play <-
    if joined
    then pure (departure >>= flip for_ (pencil active))
    else prepare active Play (Paths.playSteps connections) (route <<< Paths.Bounce)
  pure { art, play, inviting: ready, departure, fly: pencil active, cancel: clear active }
  where
  { page, drawing: { connections, bounds } } = view
  { canvas, svg, announce } = bindings page
  reduced = view.environment.reduced
  joined = parentOf connections JustDraw == Just Art

  ready = Element.matches (QuerySelector ".play-ready") canvas
  timed active duration = schedule active duration (clear active)

  -- Read the visible pencil before teardown so a reversal starts mid-arc
  departure = for (itemFor page JustDraw) \item -> ado
    area <- Element.getBoundingClientRect canvas
    point <- Element.getBoundingClientRect item
    in Position { x: point.left - area.left, y: point.top - area.top }

  route path = (Paths.plan view.drawing.canvas bounds path).path

  pencil active from = do
    clear active
    frame (Array.mapMaybe (findNode bounds) [ destination, JustDraw ])
    for_ landing \{ draw, art, ms } -> do
      trail <- if ms == 0.0 then pure [] else flight draw
      ink <- if joined && not reduced then signature draw art else pure []
      setStyle canvas "--flight-time" (time (Milliseconds ms))
      let
        scene = highlight "pencil" [ Play, Art, JustDraw, Care ] (trail <> ink)
      scene true
      timed active (round ms + if joined then 1550 else 850) (scene false)
    where
    destination = if joined then Art else Play
    landing = ado
      draw <- findNode bounds JustDraw
      art <- findNode bounds Art
      in { draw, art, ms: duration (distanceBetween from draw.bounds.marker) }
    -- A replay at rest starts with the landing
    duration (Pixels distance)
      | reduced || distance < 1.0 = 0.0
      | otherwise = min 550.0 (320.0 + distance * 0.55)
    flight draw = do
      let
        arc = route (Paths.Flight from draw)
      setStyle canvas "--flight" ("path('" <> arc <> "')")
      Array.singleton <$> makePath "trail" arc

  signature draw art = do
    setStyle canvas "--sign-start" start
    ink <- makePath "pencil-ink" (Paths.wavePath { from: draw, to: art })
    turn <- makePath "curl" curl
    pure [ ink, turn ]
    where
    { curl, start } = Paths.signature art

  frame group = do
    area <- Element.getBoundingClientRect canvas
    height <- toNumber <$> Window.innerHeight win
    let
      Pixels dy = scrollOffset { top: area.top, height } group
    when (abs dy > 1.0) $ runEffectFn2 scrollByImpl dy (if reduced then "instant" else "smooth")

  prepare :: Cleanup -> Node -> Array Paths.Step -> (Paths.Stroke -> String) -> Effect (Effect Unit)
  prepare active root steps draw = start <$> for strokes preparePath
    where
    pathClass = if root == Art then "art-ink" else "play-ball"
    caption = if root == Art then "Art connects to " else "Play bounces through "
    duration = if root == Art then 2200 else 1450
    { key, label } = describe root
    inviting = root == Play && Array.elem Art (availableParents connections JustDraw)
    targets = Array.filter (\node -> node /= root && node /= Care) (map _.to steps)
    members
      | inviting = Array.nubEq ([ Play, Care, Art, JustDraw ] <> targets)
      | otherwise = [ root, Care ] <> targets
    group = Array.mapMaybe (findNode bounds) (Array.filter (_ /= Care) members)
    -- The invitation can highlight Just Draw even after it has left Play
    visits = if root == Play then Array.mapMaybe (itemFor page <<< _.to) steps else []
    labels = intercalate ", " (map (_.label <<< describe) targets)
    message
      | inviting = "Activate Art or Care to connect Just Draw to Art."
      | Array.null targets = label
      | otherwise = caption <> labels
    strokes = if reduced then [] else Array.mapMaybe stroke steps
    stroke step = { step, from: _, to: _ } <$> findNode bounds step.from <*> findNode bounds step.to

    preparePath { step, from, to } = do
      path <- makePath pathClass (draw { from, to })
      setStyle path "animation-delay" (time step.departure)
      when (root == Play) $ setStyle path "animation-duration" (time step.duration)
      for_ (itemFor page step.to) \item ->
        setStyle item arrival (time (step.departure <> step.duration))
      pure path
      where
      arrival = "--" <> key <> "-arrival"

    start paths = do
      clear active
      when (root == Art && joined) $ setClass canvas "art-explored" true
      frame group
      showBranch paths true
      announce message
      if inviting
      then Ref.write (showBranch paths false) active
      else do
        -- Paths wait for moving nodes to settle before the first frame
        moving <- Element.matches (QuerySelector ".moving") canvas
        timed active (if moving then 2600 else duration) (showBranch paths false)

    showBranch paths enabled = do
      when inviting $ view.invite enabled
      highlight ("exploring-" <> key) members paths enabled
      for_ visits \item -> setClass item "play-visit" enabled

  highlight name members paths enabled = do
    setClass canvas name enabled
    view.restoreFeedback
    for_ members \node -> do
      for_ (itemFor page node) \item -> setClass item "explored-node" enabled
      for_ (lineFor page node) \line -> setClass line "explored-edge" enabled
    for_ paths \path -> (if enabled then DOM.appendChild else DOM.removeChild) (Element.toNode path)
      (Element.toNode svg)

  makePath pathClass d = do
    path <- Document.createElementNS (Element.namespaceURI svg) "path" document
    Element.setAttribute "class" pathClass path
    Element.setAttribute "pathLength" "1" path
    Element.setAttribute "d" d path
    pure path

  time :: Milliseconds -> String
  time (Milliseconds ms) = toString ms <> "ms"
