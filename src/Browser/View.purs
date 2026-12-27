module Browser.View (View, Drawing, Page, ArtControls, bindPage, useFallbackFont, createView) where

import Prelude

import Browser.Feedback (Feedback, setClass)
import Browser.Feedback as Feedback
import Control.Alt ((<|>))
import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_, intercalate)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs)
import Data.Number.Format (toString)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Timer as Timer
import Effect.Uncurried (EffectFn2, EffectFn3, runEffectFn2, runEffectFn3)
import Graph.Art as Art
import Graph.Connections (Connections, edges, original, parentOf)
import Graph.Connections as Connections
import Graph.Entrance as Entrance
import Graph.Geometry
  ( Distance(..)
  , NodeBounds
  , Offset(..)
  , Position(..)
  , distanceBetween
  , offsetFrom
  , translate
  , zeroOffset
  )
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Measured, Viewport)
import Graph.Model (findNode, Connection, Node(..), describe, nodeForKey, nodes)
import Graph.Navigation (FocusMove(..), nearest)
import Graph.Placement (LayoutMode(..), usesInitialCaption)
import Physics.Composition (arrange)
import Physics.Magnet as Magnet
import Physics.Simulation (Environment)
import Physics.Spacing
  ( Placement
  , Visibility(..)
  , connectionOpacity
  , connectionVisibility
  , isCovered
  , labelPadding
  , opacity
  )
import Random.LCG (Seed)
import Web.DOM.Document as Document
import Web.DOM.Element (DOMRect, Element)
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.HTML (window)
import Web.HTML.HTMLDocument as HTMLDocument
import Web.HTML.HTMLElement as HTMLElement
import Web.HTML.Window as Window

type Drawing =
  { canvas :: Canvas
  , bounds :: Array Measured
  , originalBounds :: Array Measured
  , connections :: Connections
  }

type View =
  { environment :: Environment
  , drawing :: Drawing
  , rearranged :: Boolean
  , feedback :: Feedback
  , art :: ArtControls
  , restoreFeedback :: Effect Unit
  , localPoint :: Position -> Distance -> Position
  , moveFocus :: Node -> FocusMove -> Effect Unit
  , revealFocus :: Effect Unit
  , announce :: String -> Effect Unit
  , rest :: Effect Unit
  , beginReturn :: Effect Unit
  , celebrateRestore :: Effect Unit
  , hold :: Node -> Array Node -> Effect Unit
  , render :: Maybe Connection -> Array Placement -> Effect Unit
  , release :: Effect Unit
  }

foreign import scrollByImpl :: EffectFn2 Number String Unit
foreign import setStylePropertyImpl :: EffectFn3 Element String String Unit

useFallbackFont :: Element -> Effect Unit
useFallbackFont canvas = runEffectFn3 setStylePropertyImpl canvas "font-family" "sans-serif"

find :: Element -> String -> MaybeT Effect Element
find parent selector = MaybeT $ querySelector (QuerySelector selector) (Element.toParentNode parent)

boundsFor :: { canvas :: DOMRect, marker :: DOMRect, label :: DOMRect } -> NodeBounds
boundsFor { canvas, marker, label } = do
  let
    center rect = Position
      { x: (rect.left + rect.right) / 2.0 - canvas.left
      , y: (rect.top + rect.bottom) / 2.0 - canvas.top
      }
  Geometry.nodeBounds (center marker) (marker.width / 2.0)
    { center: center label
    , halfWidth: label.width / 2.0 + labelPadding
    , halfHeight: label.height / 2.0 + labelPadding
    }

setVisibility :: Element -> Visibility -> Effect Unit
setVisibility element visibility = do
  let
    level = opacity visibility
  setClass element "crowded" (visibility == Crowded)
  runEffectFn3 setStylePropertyImpl element "--visibility" (if level == 1.0 then "" else show level)

type NodeElement =
  { node :: Node
  , item :: Element
  , focus :: Effect Unit
  , configure :: Connections -> Effect Unit
  , marker :: Element
  , label :: Element
  , drawn :: Ref.Ref Placement
  }

atRest :: Placement
atRest =
  { nodeOffset: zeroOffset
  , labelOffset: zeroOffset
  , layer: 0
  , visibility: NoDelay 1.0
  , ring: Nothing
  }

renderNode :: NodeElement -> Placement -> Effect Unit
renderNode { item, drawn } next@{ nodeOffset, labelOffset, layer, visibility } = do
  previous <- Ref.read drawn
  let
    px n = show n <> "px"
    style name value = runEffectFn3 setStylePropertyImpl item name value
    offset name fmt prev nextOffset@(Offset { x, y }) = when (prev /= nextOffset)
      $ style name (if nextOffset == zeroOffset then "" else fmt (px x) (px y))
  offset "translate" (\x y -> x <> " " <> y) previous.nodeOffset nodeOffset
  offset "--label-adjustment" (\x y -> "translate(" <> x <> ", " <> y <> ")") previous.labelOffset
    labelOffset
  when (previous.layer /= layer) $ style "--layer" (if layer == 0 then "" else show layer)
  when (previous.visibility /= visibility) do
    setVisibility item visibility
    setClass item "covered" (isCovered visibility)
  when (previous.ring /= next.ring) do
    when (isJust previous.ring /= isJust next.ring) $ setClass item "wave" (isJust next.ring)
    style "--wake" (maybe "" (px <<< _.inset) next.ring)
    style "--wave" (maybe "" (show <<< _.opacity) next.ring)
    style "--lift" (maybe "" (show <<< _.scale) next.ring)
  Ref.write next drawn

type LinePose =
  { start :: Position
  , end :: Position
  , factor :: Number
  , visibility :: Visibility
  , selected :: Boolean
  }

type LineElement = { child :: Node, line :: Element, drawn :: Ref.Ref (Maybe LinePose) }

newtype Page =
  Page
    { canvas :: Element
    , svg :: Element
    , careButton :: Element
    , announce :: String -> Effect Unit
    , elements :: Array NodeElement
    , lines :: Array LineElement
    , select :: Maybe Node -> Effect Unit
    , firstIdle :: Ref.Ref Boolean
    }

-- An edit changes a line's source, never its child or the DOM element representing it
bindPage :: Element -> Effect (Maybe Page)
bindPage canvas = runMaybeT do
  svg <- find canvas "svg"
  careButton <- find canvas "#care button"
  status <- find canvas ".announcement"
  elements <- for nodes \node -> do
    item <- find canvas ("#" <> (describe node).key)
    marker <- find item ".mark"
    label <- find item ".label"
    native <- lift $ runMaybeT $ find item "a, button"
    drawn <- lift $ Ref.new atRest
    let
      control = fromMaybe item native
      focus = for_ (HTMLElement.fromElement control) HTMLElement.focus
      configure connections = do
        let
          editable = not (Array.null (Connections.availableParents connections node))
          hint = if editable then ". Shift and left or right arrow to reconnect." else ""
          navigation = "ArrowLeft ArrowRight ArrowUp ArrowDown Home"
          shortcuts =
            if editable then navigation <> " Shift+ArrowLeft Shift+ArrowRight" else navigation
        -- Allow arrow focus on static nodes without adding them to the Tab order
        unless (isJust native)
          $ Element.setAttribute "tabindex" (if editable || node == Art then "0" else "-1") item
        when (node == Art) do
          Element.setAttribute "role" "button" control
          Element.setAttribute "aria-label" "Art, trace drawing projects" control
        Element.setAttribute "aria-keyshortcuts" shortcuts control
        for_ (parentOf connections node) \parent ->
          Element.setAttribute "aria-description"
            ("Connected to " <> (describe parent).label <> hint) control
    pure { node, item, marker, label, focus, configure, drawn }
  lines <- for (edges original) \{ child } -> do
    line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
    drawn <- lift $ Ref.new Nothing
    pure { child, line, drawn }
  firstIdle <- lift $ Ref.new true
  destination <- lift $ Ref.new Nothing
  let
    announce = flip DOM.setTextContent (Element.toNode status)
    select next = do
      previous <- Ref.read destination
      when (previous /= next) do
        for_ (previous >>= findNode elements) \old -> do
          setClass old.item "destination" false
          runEffectFn3 setStylePropertyImpl old.item "--lean" ""
        for_ (next >>= findNode elements) \new -> setClass new.item "destination" true
        Ref.write next destination
  pure $ Page { canvas, svg, careButton, announce, elements, lines, select, firstIdle }

measureNode :: DOMRect -> NodeElement -> Effect Measured
measureNode canvas entry = ado
  marker <- Element.getBoundingClientRect entry.marker
  label <- Element.getBoundingClientRect entry.label
  in { node: entry.node, bounds: boundsFor { canvas, marker, label } }

type Endpoint = { node :: Node, marker :: Position, item :: Element, drawn :: Ref.Ref Placement }

prepareEntrance :: Array Endpoint -> Array { line :: Element, edge :: Connection } -> Effect Unit
prepareEntrance endpoints links = do
  let
    marker node = _.marker <$> findNode endpoints node
    time (Milliseconds ms) = show ms <> "ms"
    branchTime element name delay = runEffectFn3 setStylePropertyImpl element name
      ("calc(var(--branch-start) + " <> time delay <> ")")
  for_ links \{ line, edge } -> for_ (findNode endpoints edge.child) \target ->
    for_ (Entrance.plan marker edge.parent target.marker) \part -> do
      let
        Position start = part.start
        Offset drift = part.drift
      runEffectFn3 setStylePropertyImpl line "transform-origin"
        (show start.x <> "px " <> show start.y <> "px")
      runEffectFn3 setStylePropertyImpl target.item "--drift"
        ("translate(" <> show drift.x <> "px," <> show drift.y <> "px)")
      runEffectFn3 setStylePropertyImpl line "--travel" (time part.duration)
      case part.timing of
        Entrance.WithGreeting -> pure unit
        Entrance.Branch { departure, arrival } -> do
          branchTime line "--departure" departure
          branchTime target.item "--arrival" arrival

-- Let the marker meet the dragged node without shifting its label or the hit test
leanToward :: Element -> Position -> Position -> Effect Unit
leanToward item marker held = do
  let
    goal = Magnet.attract { marker, target: held }
    Offset pull = Geometry.scale 0.55 (offsetFrom marker goal)
    axis n = "calc(-50% + " <> show n <> "px)"
  runEffectFn3 setStylePropertyImpl item "--lean" (axis pull.x <> " " <> axis pull.y)

prepareConnection ::
  Environment ->
  Array Endpoint ->
  LineElement ->
  Connection ->
  MaybeT Effect (Maybe Connection -> Effect Unit)
prepareConnection { viewport, reduced } endpoints { line, drawn } { child, parent } = do
  source <- MaybeT $ pure $ findNode endpoints parent
  target <- MaybeT $ pure $ findNode endpoints child
  let
    restLength = distanceBetween source.marker target.marker
    fromCare = parent == Care
    stretchOpacity = connectionOpacity viewport { fromCare, restLength }
    render preview = do
      let
        joining = preview >>= \e ->
          if e.child == child then findNode endpoints e.parent else Nothing
        origin = fromMaybe source joining
      from <- Ref.read origin.drawn
      to <- Ref.read target.drawn
      previous <- Ref.read drawn
      let
        start = translate origin.marker from.nodeOffset
        end = translate target.marker to.nodeOffset
        factor = stretchOpacity (distanceBetween start end)
        visibility = connectionVisibility from.visibility to.visibility
        selected = isJust joining
        changed :: forall a. Eq a => (LinePose -> a) -> a -> Effect Unit -> Effect Unit
        changed get value = when (maybe true (\old -> get old /= value) previous)
        point suffix (Position p) = do
          Element.setAttribute ("x" <> suffix) (show p.x) line
          Element.setAttribute ("y" <> suffix) (show p.y) line
      when (selected && not reduced && origin.node /= Care) $ leanToward origin.item start end
      changed _.selected selected $ setClass line "joining" selected
      changed _.start start $ point "1" start
      changed _.end end $ point "2" end
      changed _.visibility visibility $ setVisibility line visibility
      changed _.factor factor $ runEffectFn3 setStylePropertyImpl line "--stretch"
        (if factor == 1.0 then "" else show factor)
      Ref.write (Just { start, end, factor, visibility, selected }) drawn
  lift $ setClass line "care-connection" fromCare
  pure render

positionNode :: NodeElement -> Measured -> Effect Unit
positionNode { item } measured@{ bounds } = do
  let
    Position p = bounds.marker
    Offset labelOffset = offsetFrom bounds.marker bounds.label.center
    set name value = runEffectFn3 setStylePropertyImpl item name (show value <> "px")
  set "left" p.x
  set "top" p.y
  -- Rounding the CSS offset can shift Care by a fraction of a pixel
  if usesInitialCaption measured
  then runEffectFn3 setStylePropertyImpl item "--label-x" ""
  else set "--label-x" labelOffset.x
  set "--label-y" labelOffset.y

canReuseLayout :: Canvas -> Canvas -> Boolean
canReuseLayout before after = do
  let
    resizeTolerance = 0.15
    close a b = abs (b / a - 1.0) < resizeTolerance
    sameViewport = before.viewport == after.viewport
  sameViewport && close before.width after.width && close before.height after.height

scaleNode :: Canvas -> Canvas -> Measured -> Measured -> Measured
scaleNode before after old { node, bounds } = do
  let
    Position p = old.bounds.marker
    point =
      Position { x: p.x * (after.width / before.width), y: p.y * (after.height / before.height) }
    labelOffset = offsetFrom old.bounds.marker old.bounds.label.center
    label = bounds.label { center = translate point labelOffset }
  { node, bounds: Geometry.nodeBounds point bounds.radius label }

type ArtControls = { explore :: Effect Unit, cancel :: Effect Unit }

prepareStroke :: Page -> Document.Document -> Art.Stroke -> Effect DOM.Node
prepareStroke (Page { svg, elements }) document stroke = do
  let
    time (Milliseconds ms) = toString ms <> "ms"
    delay = Art.departure stroke
  path <- Document.createElementNS (Element.namespaceURI svg) "path" document
  Element.setAttribute "class" "art-ink" path
  Element.setAttribute "pathLength" "1" path
  Element.setAttribute "d" (Art.wavePath stroke) path
  runEffectFn3 setStylePropertyImpl path "animation-delay" (time delay)
  for_ (findNode elements stroke.to.node) \{ item } ->
    runEffectFn3 setStylePropertyImpl item "--art-arrival" (time (delay <> Milliseconds 330.0))
  pure (Element.toNode path)

prepareArt :: Page -> Drawing -> Environment -> Effect ArtControls
prepareArt page@(Page { canvas, svg, elements, lines, announce }) drawing { reduced } = do
  win <- window
  let
    { bounds, connections } = drawing
    strokes = Art.strokes connections bounds
    children = map _.to.node strokes
    members = [ Art, Care ] <> children
    group = Array.mapMaybe (findNode bounds) members
    items = Array.filter (\entry -> Array.elem entry.node members) elements
    branchLines = Array.filter (\entry -> Array.elem entry.child members) lines
    behavior = if reduced then "instant" else "smooth"
    message =
      if Array.null children
      then "Art"
      else "Art connects to " <> intercalate ", " (map (_.label <<< describe) children)
  document <- HTMLDocument.toDocument <$> Window.document win
  paths <- for (if reduced then [] else strokes) (prepareStroke page document)
  timer <- Ref.new Nothing
  let
    highlight enabled = do
      setClass canvas "exploring-art" enabled
      for_ items \{ item } -> setClass item "art-node" enabled
      for_ branchLines \{ line } -> setClass line "art-edge" enabled
      for_ paths \path ->
        (if enabled then DOM.appendChild else DOM.removeChild) path (Element.toNode svg)
    cancel = Ref.read timer >>= flip for_ \id -> do
      Timer.clearTimeout id
      Ref.write Nothing timer
      highlight false
    explore = do
      cancel
      area <- Element.getBoundingClientRect canvas
      height <- Int.toNumber <$> Window.innerHeight win
      let
        Pixels dy = Art.scrollOffset { top: area.top, height } group
      when (abs dy > 1.0) $ runEffectFn2 scrollByImpl dy behavior
      highlight true
      announce message
      -- A long return can delay the last bounce until almost 2.5 seconds after the tap.
      moving <- Element.matches (QuerySelector ".moving") canvas
      id <- Timer.setTimeout (if moving then 2600 else 2200) cancel
      Ref.write (Just id) timer
  pure { explore, cancel }

createView ::
  Page ->
  { viewport :: Viewport, reduced :: Boolean, seed :: Seed, previousGraph :: Connections } ->
  Maybe Drawing ->
  Effect (Maybe View)
createView boundPage@(Page page) settings requested = runMaybeT do
  let
    { viewport, reduced, seed, previousGraph } = settings
    { canvas, elements, careButton, announce, lines, select } = page
  win <- lift window
  initialScroll <- lift $ Window.scrollY win
  lift $ setClass canvas "interactive" true
  lift $ setClass canvas "restored" false
  area@{ width, height } <- lift $ Element.getBoundingClientRect canvas
  let
    size = { viewport, width, height }
    environment = { viewport, width, height, reduced, gutter: area.left }
  -- Current and restore positions always share the same canvas and measurements
  drawing <- lift case requested of
    Just current
      | current.canvas == size -> pure current
    _ -> do
      -- Measure the resting marker even if a lift is still easing out
      setClass canvas "measuring" true
      measured <- for elements (measureNode area)
      setClass canvas "measuring" false
      let
        graph = maybe original _.connections requested
        fit connections select = case requested of
          Just current
            | canReuseLayout current.canvas size -> arrange Rebalance seed size connections
              (Array.zipWith (scaleNode current.canvas size) (select current) measured)
          _ -> arrange Fresh seed size connections measured
      bounds <- fit graph _.bounds
      originalBounds <- case requested of
        Just current
          | graph /= original || current.bounds /= current.originalBounds ->
            fit original _.originalBounds
        _ -> pure bounds
      pure { canvas: size, bounds, originalBounds, connections: graph }
  let
    { connections, bounds: nodeBounds, originalBounds } = drawing
    rearranged = connections /= original || nodeBounds /= originalBounds
    action = if rearranged then "Return to original connections" else "Shuffle connections"
    links = edges connections
    connectionElements = Array.zipWith (\{ line } edge -> { line, edge }) lines links
    changedConnections = Array.mapMaybe changedConnection connectionElements
    changedConnection { edge: { parent, child }, line }
      | parentOf previousGraph child == Just parent = Nothing
      | otherwise = findNode elements parent <#> \{ item } -> { item, line }
    endpoint { item, drawn } { node, bounds } = { node, item, marker: bounds.marker, drawn }
    endpoints = Array.zipWith endpoint elements nodeBounds
  -- Both arrays follow the authored child order, even after a reconnection
  renderLines <- Array.zipWithA (prepareConnection environment endpoints) lines links
  feedback <- lift $ Feedback.create win
    { connections, elements, connectionElements, seed, reduced, firstIdle: page.firstIdle }
  art <- lift $ prepareArt boundPage drawing environment
  lift do
    unless (reduced || isJust requested) $ prepareEntrance endpoints connectionElements
    setClass canvas "rearranged" rearranged
    for_ (Array.zipWith positionNode elements nodeBounds) identity
    Element.setAttribute "aria-label" ("Care — " <> action) careButton
    Element.setAttribute "title" action careButton
    Element.setAttribute "aria-description" "Control or Command + Z to undo. Add Shift to redo."
      careButton
    Element.removeAttribute "disabled" careButton
    for_ elements \entry -> entry.configure connections
  let
    moveFocus node direction = do
      target <- case direction of
        Home -> pure (Just Care)
        Towards arrow -> do
          markers <- for endpoints \entry -> do
            pose <- Ref.read entry.drawn
            pure { node: entry.node, marker: translate entry.marker pose.nodeOffset }
          pure (nearest arrow node markers)
      for_ (target >>= findNode elements) _.focus
      -- Focusing the active button again won't scroll it into view
      when (node == Care && target == Just Care) (reveal Care)
    selected selector = do
      item <- find canvas selector
      key <- lift $ Element.id item
      MaybeT $ pure $ nodeForKey key
    focused = selected "li:focus-visible, li:has(:focus-visible)"
    restoreFeedback =
      runMaybeT (focused <|> selected ".hover-enabled li:hover") >>= feedback.highlightPath
    revealFocus = runMaybeT focused >>= flip for_ reveal
    documentTop = area.top + initialScroll
    localPoint (Position point) (Pixels scroll) =
      Position { x: point.x - area.left, y: point.y - documentTop + scroll }
    reveal node = for_ (findNode nodeBounds node) \{ bounds } -> do
      viewportHeight <- Int.toNumber <$> Window.innerHeight win
      scrollY <- Window.scrollY win
      let
        { center: Position center, halfHeight } = bounds.footprint
        y = documentTop - scrollY + center.y
      when (y - halfHeight < 8.0 || y + halfHeight > viewportHeight - 8.0)
        $ Window.scrollBy 0 (Int.round (y - viewportHeight / 2.0)) win
    highlightReconnections enabled = for_ changedConnections \{ item, line } -> do
      setClass item "receiving" enabled
      setClass line "joined" enabled
    beginReturn = setClass canvas "moving" true *> highlightReconnections true
    markDrag held availableParents = for_ elements \{ item, node } -> do
      setClass item "held" (Just node == held)
      setClass item "available" (Array.elem node availableParents)
    hold node availableParents = do
      feedback.highlightBranch node
      highlightReconnections false
      setClass canvas "moving" true
      markDrag (Just node) availableParents
    clearDrag = markDrag Nothing []
    render preview placements = do
      select (map _.parent preview)
      for_ (Array.zipWith renderNode elements placements) identity
      for_ renderLines \draw -> draw preview
    rest = do
      highlightReconnections false
      clearDrag
      setClass canvas "moving" false
      render Nothing (Array.replicate (Array.length elements) atRest)
  pure
    { environment
    , drawing
    , rearranged
    , feedback
    , art
    , restoreFeedback
    , moveFocus
    , revealFocus
    , localPoint
    , announce
    , hold
    , release: feedback.clearFeedback *> select Nothing *> clearDrag
    , render
    , rest
    , beginReturn
    , celebrateRestore: unless reduced $ setClass canvas "restored" true
    }
