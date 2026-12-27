module Browser.View (View, Drawing, Page, bindPage, createView) where

import Prelude

import Browser.Feedback (Feedback, setClass)
import Browser.Feedback as Feedback
import Control.Alt ((<|>))
import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Graph.Connections (Connections, edges, original, parentOf)
import Graph.Connections as Connections
import Graph.Geometry
  (NodeBounds, Offset(..), Position(..), distance, offsetFrom, translate, zeroOffset)
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Measured, Viewport)
import Graph.Model (findNode, Connection, Node(..), describe, nodeForKey, nodes)
import Graph.Navigation (FocusMove(..), nearest)
import Graph.Placement (LayoutMode(..))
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
import Web.DOM.Element (DOMRect, Element)
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.HTML (window)
import Web.HTML.HTMLElement as HTMLElement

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
  , restoreFeedback :: Effect Unit
  , origin :: Position
  , moveFocus :: Node -> FocusMove -> Effect Unit
  , keyboardFocus :: Effect (Maybe Node)
  , announce :: String -> Effect Unit
  , rest :: Effect Unit
  , beginReturn :: Effect Unit
  , celebrateRestore :: Effect Unit
  , hold :: Node -> Array Node -> Effect Unit
  , render :: Maybe Connection -> Array Placement -> Effect Unit
  , release :: Effect Unit
  }

foreign import setStylePropertyImpl :: EffectFn3 Element String String Unit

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
    delayed = case visibility of
      Crowded -> true
      NoDelay _ -> false
  setClass element "crowded" delayed
  runEffectFn3 setStylePropertyImpl element "--visibility" (if level == 1.0 then "" else show level)

type NodeElement =
  { node :: Node
  , item :: Element
  , native :: Maybe Element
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
  when (previous.nodeOffset /= nodeOffset) do
    let
      Offset delta = nodeOffset
    style "translate" (if nodeOffset == zeroOffset then "" else px delta.x <> " " <> px delta.y)
  when (previous.labelOffset /= labelOffset) do
    let
      Offset shift = labelOffset
    style "--label-adjustment"
      $ if labelOffset == zeroOffset
        then ""
        else "translate(" <> px shift.x <> ", " <> px shift.y <> ")"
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

type LineElement = { line :: Element, drawn :: Ref.Ref (Maybe LinePose) }

newtype Page =
  Page
    { canvas :: Element
    , careButton :: Element
    , status :: Element
    , elements :: Array NodeElement
    , lines :: Array LineElement
    , destination :: Ref.Ref (Maybe Node)
    , discovery :: Ref.Ref Feedback.Discovery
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
    pure { node, item, marker, label, native, drawn }
  lines <- for (edges original) \{ child } -> do
    line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
    drawn <- lift $ Ref.new Nothing
    pure { line, drawn }
  destination <- lift $ Ref.new Nothing
  discovery <- lift $ Ref.new Feedback.Exploring
  pure $ Page { canvas, careButton, status, elements, lines, destination, discovery }

measureNode :: DOMRect -> NodeElement -> Effect Measured
measureNode canvas entry = ado
  marker <- Element.getBoundingClientRect entry.marker
  label <- Element.getBoundingClientRect entry.label
  in { node: entry.node, bounds: boundsFor { canvas, marker, label } }

controlFor :: NodeElement -> Element
controlFor entry = fromMaybe entry.item entry.native

type Endpoint = { node :: Node, marker :: Position, item :: Element, drawn :: Ref.Ref Placement }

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
    restLength = distance (offsetFrom source.marker target.marker)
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
        start@(Position a) = translate origin.marker from.nodeOffset
        end@(Position b) = translate target.marker to.nodeOffset
        factor = stretchOpacity (distance (offsetFrom start end))
        visibility = connectionVisibility from.visibility to.visibility
        selected = isJust joining
      when (selected && not reduced && origin.node /= Care) $ leanToward origin.item start end
      when (maybe true (\old -> old.selected /= selected) previous)
        $ setClass line "joining" selected
      when (maybe true (\old -> old.start /= start) previous) do
        Element.setAttribute "x1" (show a.x) line
        Element.setAttribute "y1" (show a.y) line
      when (maybe true (\old -> old.end /= end) previous) do
        Element.setAttribute "x2" (show b.x) line
        Element.setAttribute "y2" (show b.y) line
      when (maybe true (\old -> old.visibility /= visibility) previous)
        $ setVisibility line visibility
      when (maybe true (\old -> old.factor /= factor) previous)
        $ runEffectFn3 setStylePropertyImpl line "--stretch"
            (if factor == 1.0 then "" else show factor)
      Ref.write (Just { start, end, factor, visibility, selected }) drawn
  lift $ setClass line "care-connection" fromCare
  pure render

positionNode :: NodeElement -> Measured -> Effect Unit
positionNode { item } { bounds } = do
  let
    Position p = bounds.marker
    Offset labelOffset = offsetFrom bounds.marker bounds.label.center
    set name value = runEffectFn3 setStylePropertyImpl item name (show value <> "px")
  set "left" p.x
  set "top" p.y
  set "--label-x" labelOffset.x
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

createView ::
  Page ->
  { viewport :: Viewport
  , reduced :: Boolean
  , seed :: Seed
  , previousGraph :: Connections
  , requestFrame :: Effect Unit
  } ->
  Maybe Drawing ->
  Effect (Maybe View)
createView (Page page) settings requested = runMaybeT do
  let
    { viewport, reduced, seed, previousGraph, requestFrame } = settings
    { canvas, elements, careButton, status, lines, destination } = page
  win <- lift window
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
    action = if rearranged then "Restore original connections" else "Shuffle connections"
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
    { connections
    , elements
    , connectionElements
    , seed
    , reduced
    , bounds: nodeBounds
    , viewport
    , discovery: page.discovery
    , requestFrame
    }
  lift do
    setClass canvas "rearranged" rearranged
    for_ (Array.zipWith positionNode elements nodeBounds) identity
    Element.setAttribute "aria-label" ("Care — " <> action) careButton
    Element.setAttribute "title" action careButton
    Element.removeAttribute "disabled" careButton
    for_ elements \entry@{ node, item, native } -> do
      let
        control = controlFor entry
        availableParents = Connections.availableParents connections node
        name = maybe "" (\n -> (describe n).label) (parentOf connections node)
        navigation = "ArrowLeft ArrowRight ArrowUp ArrowDown Home"
      -- Allow arrow focus on static nodes without adding them to the Tab order
      unless (isJust native)
        $ Element.setAttribute "tabindex" (if Array.null availableParents then "-1" else "0") item
      if Array.null availableParents
      then do
        Element.setAttribute "aria-keyshortcuts" navigation control
        Element.removeAttribute "aria-description" control
      else do
        Element.setAttribute "aria-keyshortcuts" (navigation <> " Shift+ArrowLeft Shift+ArrowRight")
          control
        Element.setAttribute "aria-description"
          ("Connected to " <> name <> ". Shift and left or right arrow to reconnect.") control
  let
    moveFocus node direction = do
      target <- case direction of
        Home -> pure (Just Care)
        Towards arrow -> do
          markers <- for endpoints \entry -> do
            pose <- Ref.read entry.drawn
            pure { node: entry.node, marker: translate entry.marker pose.nodeOffset }
          pure (nearest arrow node markers)
      let
        control = controlFor <$> (target >>= findNode elements)
      for_ (control >>= HTMLElement.fromElement) HTMLElement.focus
    selected selector = do
      item <- find canvas selector
      key <- lift $ Element.id item
      MaybeT $ pure $ nodeForKey key
    focused = selected "li:focus-visible, li:has(:focus-visible)"
    restoreFeedback =
      runMaybeT (focused <|> selected ".hover-enabled li:hover") >>= feedback.highlightPath
    keyboardFocus = runMaybeT focused
    origin = Position { x: area.left, y: area.top }
    announce = flip DOM.setTextContent (Element.toNode status)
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
    select next = do
      previous <- Ref.read destination
      when (previous /= next) do
        for_ (previous >>= findNode elements) \old -> do
          setClass old.item "destination" false
          runEffectFn3 setStylePropertyImpl old.item "--lean" ""
        for_ (next >>= findNode elements) \new -> setClass new.item "destination" true
        Ref.write next destination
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
    , restoreFeedback
    , moveFocus
    , keyboardFocus
    , origin
    , announce
    , hold
    , release: feedback.clearFeedback *> select Nothing *> clearDrag
    , render
    , rest
    , beginReturn
    , celebrateRestore: unless reduced $ setClass canvas "restored" true
    }
