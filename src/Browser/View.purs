module Browser.View (View, Drawing, Page, setStyle, bindPage, createView) where

import Prelude

import Browser.Feedback (Feedback, setClass)
import Browser.Feedback as Feedback
import Control.Alt ((<|>))
import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Graph.Connections (Connections, edges, original, parentOf)
import Graph.Connections as Connections
import Graph.Entrance as Entrance
import Graph.Geometry (Distance(..), Offset(..), Position(..))
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Measured, Viewport)
import Graph.Model (findNode, Connection, Node(..), describe, nodeForKey, nodes)
import Graph.Navigation (FocusMove(..), nearest)
import Graph.Placement (LayoutMode(..), usesInitialCaption)
import Physics.Composition (arrange)
import Physics.Magnet as Magnet
import Physics.Simulation (Environment)
import Physics.Spacing (Placement, Visibility(..))
import Physics.Spacing as Spacing
import Random.LCG (Seed)
import Web.DOM.Element (DOMRect, Element)
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.HTML (window)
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
  , canvas :: Element
  , svg :: Element
  , itemFor :: Node -> Maybe Element
  , lineFor :: Node -> Maybe Element
  , restoreFeedback :: Effect Unit
  , localPoint :: Position -> Distance -> Position
  , moveFocus :: Node -> FocusMove -> Effect Unit
  , revealFocus :: Effect Unit
  , announce :: String -> Effect Unit
  , invite :: Boolean -> Effect Unit
  , rest :: Effect Unit
  , beginReturn :: Effect Unit
  , celebrateRestore :: Effect Unit
  , hold :: Node -> Array Node -> Effect Unit
  , render :: Maybe Connection -> Array Placement -> Effect Unit
  , release :: Effect Unit
  }

foreign import setStylePropertyImpl :: EffectFn3 Element String String Unit

setStyle :: Element -> String -> String -> Effect Unit
setStyle element name value = runEffectFn3 setStylePropertyImpl element name value

find :: Element -> String -> MaybeT Effect Element
find parent selector = MaybeT $ querySelector (QuerySelector selector) (Element.toParentNode parent)

measureNode :: DOMRect -> NodeElement -> Effect Measured
measureNode canvas { node, marker, label } = ado
  dot <- Element.getBoundingClientRect marker
  text <- Element.getBoundingClientRect label
  in { node, bounds: Geometry.nodeBounds (center dot) (dot.width / 2.0) (caption text) }
  where
  center rect = Position
    { x: (rect.left + rect.right) / 2.0 - canvas.left
    , y: (rect.top + rect.bottom) / 2.0 - canvas.top
    }
  caption rect =
    { center: center rect
    , halfWidth: rect.width / 2.0 + Spacing.labelPadding
    , halfHeight: rect.height / 2.0 + Spacing.labelPadding
    }

setVisibility :: Element -> Visibility -> Effect Unit
setVisibility element visibility = do
  let
    level = Spacing.opacity visibility
  setClass element "crowded" (visibility == Crowded)
  setStyle element "--visibility" (if level == 1.0 then "" else show level)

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
  { nodeOffset: Geometry.zeroOffset
  , labelOffset: Geometry.zeroOffset
  , layer: 0
  , visibility: NoDelay 1.0
  , ring: Nothing
  }

renderNode :: NodeElement -> Placement -> Effect Unit
renderNode { item, drawn } next@{ nodeOffset, labelOffset, layer, visibility } = do
  previous <- Ref.read drawn
  offset "translate" (\x y -> x <> " " <> y) previous.nodeOffset nodeOffset
  offset "--label-adjustment" (\x y -> "translate(" <> x <> ", " <> y <> ")") previous.labelOffset
    labelOffset
  when (previous.layer /= layer) do
    style "--layer" (if layer == 0 then "" else show layer)
    setClass item "destination" (layer == Spacing.destinationLayer)
    when (previous.layer == Spacing.destinationLayer) $ style "--lean" ""
  when (previous.visibility /= visibility) do
    setVisibility item visibility
    setClass item "covered" (Spacing.isCovered visibility)
  when (previous.ring /= next.ring) do
    when (isJust previous.ring /= isJust next.ring) $ setClass item "wave" (isJust next.ring)
    style "--wake" (maybe "" (px <<< _.inset) next.ring)
    style "--wave" (maybe "" (show <<< _.opacity) next.ring)
    style "--lift" (maybe "" (show <<< _.scale) next.ring)
  Ref.write next drawn
  where
  px n = show n <> "px"
  style name value = setStyle item name value
  offset name fmt prev nextOffset@(Offset { x, y }) = when (prev /= nextOffset)
    $ style name (if nextOffset == Geometry.zeroOffset then "" else fmt (px x) (px y))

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
    , firstIdle :: Ref.Ref Boolean
    }

-- An edit changes a line's source, never its child or the DOM element representing it
bindPage :: Element -> Effect (Maybe Page)
bindPage canvas = runMaybeT do
  svg <- find canvas "svg"
  careButton <- find canvas "#care button"
  status <- find canvas ".announcement"
  elements <- for nodes bindNode
  lines <- for (edges original) (bindLine svg)
  firstIdle <- lift $ Ref.new true
  let
    announce = flip DOM.setTextContent (Element.toNode status)
  pure $ Page { canvas, svg, careButton, announce, elements, lines, firstIdle }
  where
  bindNode node = do
    item <- find canvas ("#" <> (describe node).key)
    marker <- find item ".mark"
    label <- find item ".label"
    native <- lift $ runMaybeT $ find item "a, button"
    drawn <- lift $ Ref.new atRest
    let
      control = fromMaybe item native
      focus = for_ (HTMLElement.fromElement control) HTMLElement.focus
    pure { node, item, marker, label, focus, configure: configure node item native, drawn }

  configure node item native connections = do
    -- Allow arrow focus on static nodes without adding them to the Tab order
    unless (isJust native)
      $ Element.setAttribute "tabindex" (if editable || explorable then "0" else "-1") item
    when explorable $ Element.setAttribute "role" "button" control
    when (node == Play) $ Element.setAttribute "aria-label" playLabel control
    Element.setAttribute "aria-keyshortcuts" shortcuts control
    for_ (parentOf connections node) \parent ->
      Element.setAttribute "aria-description" ("Connected to " <> (describe parent).label <> hint)
        control
    where
    control = fromMaybe item native
    playLabel
      | parentOf connections JustDraw == Just Art = "Play, replay Just Draw’s landing"
      | otherwise = "Play, bounce between projects"
    explorable = node == Art || node == Play
    editable = not (Array.null (Connections.availableParents connections node))
    hint = if editable then ". Shift and left or right arrow to reconnect." else ""
    navigation = "ArrowLeft ArrowRight ArrowUp ArrowDown Home"
    shortcuts = if editable then navigation <> " Shift+ArrowLeft Shift+ArrowRight" else navigation

  bindLine svg { child } = do
    line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
    drawn <- lift $ Ref.new Nothing
    pure { child, line, drawn }

type Endpoint = { node :: Node, marker :: Position, item :: Element, drawn :: Ref.Ref Placement }

prepareEntrance :: Array Endpoint -> Element -> Endpoint -> Endpoint -> Effect Unit
prepareEntrance endpoints line source target = do
  setStyle line "transform-origin" (show start.x <> "px " <> show start.y <> "px")
  setStyle target.item "--drift" ("translate(" <> show drift.x <> "px," <> show drift.y <> "px)")
  setStyle line "--travel" (time part.duration)
  unless (source.node == Jay) do
    branchTime line "--departure" part.departure
    branchTime target.item "--arrival" (part.departure <> part.duration)
  where
  Position start = source.marker
  part = Entrance.plan endpoints source target
  Offset drift = part.drift
  time (Milliseconds ms) = show ms <> "ms"
  branchTime element name delay =
    setStyle element name ("calc(var(--branch-start) + " <> time delay <> ")")

-- Let the marker meet the dragged node without shifting its label or the hit test
leanToward :: Element -> Position -> Position -> Effect Unit
leanToward item marker held = setStyle item "--lean" (axis pull.x <> " " <> axis pull.y)
  where
  goal = Magnet.attract { marker, target: held }
  Offset pull = Geometry.scale 0.55 (Geometry.offsetFrom marker goal)
  axis n = "calc(-50% + " <> show n <> "px)"

prepareConnection ::
  Environment ->
  Array Endpoint ->
  Boolean ->
  LineElement ->
  Connection ->
  MaybeT Effect (Maybe Connection -> Effect Unit)
prepareConnection { viewport, reduced } endpoints entering { line, drawn } { child, parent } = do
  source <- MaybeT $ pure $ findNode endpoints parent
  target <- MaybeT $ pure $ findNode endpoints child
  lift do
    setClass line "care-connection" fromCare
    when entering $ prepareEntrance endpoints line source target
    let
      restLength = Geometry.distanceBetween source.marker target.marker
      stretch = Spacing.connectionOpacity viewport { fromCare, restLength }
    pure \preview -> do
      let
        joining = preview >>= \e ->
          if e.child == child then findNode endpoints e.parent else Nothing
        origin = fromMaybe source joining
        selected = isJust joining
      from <- Ref.read origin.drawn
      to <- Ref.read target.drawn
      previous <- Ref.read drawn
      let
        start = Geometry.translate origin.marker from.nodeOffset
        end = Geometry.translate target.marker to.nodeOffset
        visibility = Spacing.connectionVisibility from.visibility to.visibility
        factor = stretch (Geometry.distanceBetween start end)
        next = { start, end, selected, factor, visibility }
        changed :: forall a. Eq a => (LinePose -> a) -> Boolean
        changed get = maybe true (\old -> get old /= get next) previous
      when (selected && not reduced && origin.node /= Care) $ leanToward origin.item start end
      when (changed _.selected) $ setClass line "joining" selected
      when (changed _.start) $ point "1" start
      when (changed _.end) $ point "2" end
      when (changed _.visibility) $ setVisibility line visibility
      when (changed _.factor)
        $ setStyle line "--stretch" (if factor == 1.0 then "" else show factor)
      Ref.write (Just next) drawn
  where
  fromCare = parent == Care
  point suffix (Position p) = do
    Element.setAttribute ("x" <> suffix) (show p.x) line
    Element.setAttribute ("y" <> suffix) (show p.y) line

positionNode :: NodeElement -> Measured -> Effect Unit
positionNode { item } measured@{ bounds } = do
  set "left" p.x
  set "top" p.y
  -- Rounding the CSS offset can shift Care by a fraction of a pixel
  if usesInitialCaption measured
  then setStyle item "--label-x" ""
  else set "--label-x" labelOffset.x
  set "--label-y" labelOffset.y
  where
  Position p = bounds.marker
  Offset labelOffset = Geometry.offsetFrom bounds.marker bounds.label.center
  set name value = setStyle item name (show value <> "px")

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
    labelOffset = Geometry.offsetFrom old.bounds.marker old.bounds.label.center
    label = bounds.label { center = Geometry.translate point labelOffset }
  { node, bounds: Geometry.nodeBounds point bounds.radius label }

createView ::
  Page ->
  { viewport :: Viewport, reduced :: Boolean, seed :: Seed, previousGraph :: Connections } ->
  Maybe Drawing ->
  Effect (Maybe View)
createView (Page page) settings requested = runMaybeT do
  win <- lift window
  initialScroll <- lift $ Window.scrollY win
  lift $ setClass canvas "interactive" true
  lift $ setClass canvas "restored" false
  area@{ width, height } <- lift $ Element.getBoundingClientRect canvas
  let
    size = { viewport, width, height }
  drawing <- lift $ layout area size
  prepare { win, area, initialScroll, drawing }
  where
  { viewport, reduced, seed, previousGraph } = settings
  { canvas, elements, careButton, announce, lines, firstIdle } = page

  -- Current and restore positions always share the same canvas and measurements
  layout area size = case requested of
    Just current
      | current.canvas == size -> pure current
    _ -> do
      -- Measure the resting marker even if a lift is still easing out
      setClass canvas "measuring" true
      measured <- for elements (measureNode area)
      setClass canvas "measuring" false
      bounds <- fit measured graph _.bounds
      originalBounds <- case requested of
        Just current
          | graph /= original || current.bounds /= current.originalBounds ->
            fit measured original _.originalBounds
        _ -> pure bounds
      pure { canvas: size, bounds, originalBounds, connections: graph }
    where
    graph = maybe original _.connections requested
    fit measured connections getBounds = case requested of
      Just current
        | canReuseLayout current.canvas size -> arrange Rebalance seed size connections
          (Array.zipWith (scaleNode current.canvas size) (getBounds current) measured)
      _ -> arrange Fresh seed size connections measured

  prepare { win, area, initialScroll, drawing } = do
    -- Both arrays follow the authored child order, even after a reconnection
    let
      entering = not (reduced || isJust requested)
    renderLines <- Array.zipWithA (prepareConnection environment endpoints entering) lines links
    feedback <- lift $ Feedback.create win
      { canvas, connections, elements, connectionElements, seed, reduced, firstIdle }
    lift do
      setClass canvas "rearranged" rearranged
      for_ (Array.zipWith positionNode elements nodeBounds) identity
      invite false
      Element.setAttribute "aria-description" "Control or Command + Z to undo. Add Shift to redo."
        careButton
      Element.removeAttribute "disabled" careButton
      for_ elements \entry -> entry.configure connections
    pure
      { environment
      , drawing
      , rearranged
      , feedback
      , canvas
      , svg: page.svg
      , itemFor: \node -> _.item <$> findNode elements node
      , lineFor: \node -> _.line <$> Array.find (\entry -> entry.child == node) lines
      , restoreFeedback: restoreFeedback feedback
      , moveFocus
      , revealFocus
      , localPoint
      , announce
      , invite
      , hold: hold feedback
      , release: feedback.clearFeedback *> clearDrag
      , render: render renderLines
      , rest: rest renderLines
      , beginReturn
      , celebrateRestore: unless reduced $ setClass canvas "restored" true
      }
    where
    environment = { viewport, width: area.width, height: area.height, reduced, gutter: area.left }
    { connections, bounds: nodeBounds, originalBounds } = drawing
    rearranged = connections /= original || nodeBounds /= originalBounds
    invite enabled = do
      setClass canvas "play-ready" enabled
      Element.setAttribute "aria-label" ("Care — " <> action) careButton
      Element.setAttribute "title" action careButton
      for_ (findNode elements Art) \art ->
        Element.setAttribute "aria-label"
          (if enabled then "Art, connect Just Draw" else "Art, trace drawing projects") art.item
      where
      action
        | enabled = "Connect Just Draw to Art"
        | rearranged = "Return to original connections"
        | otherwise = "Shuffle connections"
    links = edges connections
    connectionElements = Array.zipWith (\{ line } edge -> { line, edge }) lines links
    changedConnections = Array.mapMaybe changedConnection connectionElements
    changedConnection { edge: { parent, child }, line }
      | parentOf previousGraph child == Just parent = Nothing
      | otherwise = findNode elements parent <#> \{ item } -> { item, line }
    endpoint { item, drawn } { node, bounds } = { node, item, marker: bounds.marker, drawn }
    endpoints = Array.zipWith endpoint elements nodeBounds

    moveFocus node direction = do
      target <- case direction of
        Home -> pure (Just Care)
        Towards arrow -> do
          markers <- for endpoints \entry -> do
            pose <- Ref.read entry.drawn
            pure { node: entry.node, marker: Geometry.translate entry.marker pose.nodeOffset }
          pure (nearest arrow node markers)
      for_ (target >>= findNode elements) _.focus
      -- Focusing the active button again won't scroll it into view
      when (node == Care && target == Just Care) (reveal Care)
    selected selector = do
      item <- find canvas selector
      key <- lift $ Element.id item
      MaybeT $ pure $ nodeForKey key
    focused = selected "li:focus-visible, li:has(:focus-visible)"
    restoreFeedback feedback =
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
    hold feedback node availableParents = do
      feedback.highlightBranch node
      highlightReconnections false
      setClass canvas "moving" true
      markDrag (Just node) availableParents
    clearDrag = markDrag Nothing []
    render renderLines preview placements = do
      for_ (Array.zipWith renderNode elements placements) identity
      for_ renderLines \draw -> draw preview
    rest renderLines = do
      highlightReconnections false
      clearDrag
      setClass canvas "moving" false
      render renderLines Nothing (Array.replicate (Array.length elements) atRest)
