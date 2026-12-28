module Exploration.Playback (Controls, create) where

import Prelude

import Browser.Feedback (setClass)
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
import Effect.Timer as Timer
import Effect.Uncurried (EffectFn2, runEffectFn2)
import Exploration.Art as Art
import Exploration.Play as Play
import Graph.Connections (availableParents, parentOf)
import Graph.Geometry (Distance(..), Position(..), distanceBetween)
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

type Controls =
  { art :: Effect Unit
  , play :: Effect Unit
  , inviting :: Effect Boolean
  , departure :: Effect (Maybe Position)
  , fly :: Position -> Effect Unit
  , cancel :: Effect Unit
  }

data Active = Idle | Inviting (Effect Unit) | Playing Timer.TimeoutId (Effect Unit)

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
  active <- Ref.new Idle
  setClass canvas "art-connected" joined
  unless joined $ setClass canvas "art-explored" false
  let
    session = { win, document, active }
  art <- prepare session artBranch
  play <-
    if joined then pure (departure >>= flip for_ (pencil session)) else prepare session playBranch
  pure
    { art
    , play
    , inviting: isInvitation <$> Ref.read active
    , departure
    , fly: pencil session
    , cancel: cancel active
    }
  where
  { canvas, svg, drawing: { connections, bounds } } = view
  reduced = view.environment.reduced
  joined = parentOf connections JustDraw == Just Art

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
    , draw: route <<< Play.Bounce
    , pathClass: "play-ball"
    , caption: "Play bounces through "
    , duration: 1450
    }

  isInvitation = case _ of
    Idle -> false
    Inviting _ -> true
    Playing _ _ -> false

  cancel active = do
    Ref.read active >>= case _ of
      Idle -> pure unit
      Inviting clear -> clear
      Playing timer clear -> Timer.clearTimeout timer *> clear
    Ref.write Idle active

  timed active duration clear = do
    timer <- Timer.setTimeout duration (cancel active)
    Ref.write (Playing timer clear) active

  -- Read the visible pencil before teardown so a reversal starts mid-arc
  departure = for (view.itemFor JustDraw) \item -> ado
    area <- Element.getBoundingClientRect canvas
    point <- Element.getBoundingClientRect item
    in Position { x: point.left - area.left, y: point.top - area.top }

  route = Play.path view.drawing.canvas bounds

  pencil { win, active, document } from = do
    cancel active
    frame win (Array.mapMaybe (findNode bounds) [ Care, destination, JustDraw ])
    for_ landing \{ draw, art, ms } -> do
      trail <- if ms == 0.0 then pure [] else flight draw
      ink <- if joined && not reduced then signature document draw art else pure []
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
        arc = route (Play.Flight from draw)
      setStyle canvas "--flight" ("path('" <> arc <> "')")
      Array.singleton <$> makePath document "trail" arc

  signature document draw art = do
    setStyle canvas "--sign-start" start
    ink <- makePath document "pencil-ink" (Art.wavePath { from: draw, to: art })
    turn <- makePath document "curl" curl
    pure [ ink, turn ]
    where
    { curl, start } = Art.signature art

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
    inviting = root == Play && Array.elem Art (availableParents connections JustDraw)
    targets = Array.filter (\node -> node /= root && node /= Care) (map _.to steps)
    members
      | inviting = Array.nubEq ([ Play, Care, Art, JustDraw ] <> targets)
      | otherwise = [ root, Care ] <> targets
    group = Array.mapMaybe (findNode bounds) members
    -- The invitation can highlight Just Draw even after it has left Play
    visits = if root == Play then Array.mapMaybe (view.itemFor <<< _.to) steps else []
    labels = intercalate ", " (map (_.label <<< describe) targets)
    message
      | inviting = "Activate Art or Care to connect Just Draw to Art."
      | Array.null targets = label
      | otherwise = caption <> labels
    strokes = if reduced then [] else Array.mapMaybe stroke steps
    stroke step = ado
      from <- findNode bounds step.from
      to <- findNode bounds step.to
      in { step, from, to }

    start paths = do
      cancel active
      when (root == Art && joined) $ setClass canvas "art-explored" true
      frame win group
      showBranch paths true
      view.announce message
      let
        clear = showBranch paths false
      if inviting
      then Ref.write (Inviting clear) active
      else do
        -- Paths wait for moving nodes to settle before the first frame
        moving <- Element.matches (QuerySelector ".moving") canvas
        timed active (if moving then 2600 else duration) clear

    showBranch paths enabled = do
      when inviting $ view.invite enabled
      highlight ("exploring-" <> key) members paths enabled
      for_ visits \item -> setClass item "play-visit" enabled

  highlight name members paths enabled = do
    setClass canvas name enabled
    view.restoreFeedback
    for_ (Array.mapMaybe view.itemFor members) \item -> setClass item "explored-node" enabled
    for_ (Array.mapMaybe view.lineFor members) \line -> setClass line "explored-edge" enabled
    for_ paths \path -> (if enabled then DOM.appendChild else DOM.removeChild) (Element.toNode path)
      (Element.toNode svg)

  makePath document pathClass d = do
    path <- Document.createElementNS (Element.namespaceURI svg) "path" document
    Element.setAttribute "class" pathClass path
    Element.setAttribute "pathLength" "1" path
    Element.setAttribute "d" d path
    pure path

  preparePath document { draw, pathClass, root } { step, from, to } = do
    path <- makePath document pathClass (draw { from, to })
    setStyle path "animation-delay" (time step.departure)
    when (root == Play) $ setStyle path "animation-duration" (time step.duration)
    for_ (view.itemFor step.to) \item ->
      setStyle item arrival (time (step.departure <> step.duration))
    pure path
    where
    arrival = "--" <> (describe root).key <> "-arrival"

  time :: Milliseconds -> String
  time (Milliseconds ms) = toString ms <> "ms"
