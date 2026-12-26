module Browser.View (View, LayoutSnapshot, createView, setClass) where

import Prelude

import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Graph.Connections (Connections, availableParents, original, parentOf)
import Graph.Geometry
  (NodeBounds, Offset(..), Position(..), distance, offsetFrom, translate, zeroOffset)
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Measured, Viewport)
import Graph.Model (Connection, Node(..), connectionKind, describe, mainConnections, nodes)
import Graph.Navigation (FocusMove(..), nearest)
import Graph.Placement (LayoutMode(..))
import Hylograph.HATS.Stage (drawAttribute)
import Physics.Composition (arrange)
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
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (DOMRect, Element)
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.HTML.HTMLElement as HTMLElement

type LayoutSnapshot = { canvas :: Canvas, bounds :: Array Measured }

type View =
  { environment :: Environment
  , layout :: LayoutSnapshot
  , originalLayout :: Maybe LayoutSnapshot
  , connections :: Connections
  , origin :: Position
  , moveFocus :: Node -> FocusMove -> Effect Unit
  , keyboardFocus :: Effect (Maybe Node)
  , announce :: String -> Effect Unit
  , rest :: Effect Unit
  , beginReturn :: Effect Unit
  , hold :: Node -> Array Node -> Effect Unit
  , render :: Maybe Connection -> Array Placement -> Effect Unit
  , release :: Effect Unit
  }

foreign import setStylePropertyImpl :: EffectFn3 Element String String Unit

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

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
  , bounds :: NodeBounds
  , drawn :: Ref.Ref Placement
  }

atRest :: Node -> Placement
atRest node =
  { node
  , nodeOffset: zeroOffset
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

measureNode :: Element -> DOMRect -> Maybe (Array Measured) -> Node -> MaybeT Effect NodeElement
measureNode canvas area cachedBounds node = do
  item <- find canvas ("#" <> (describe node).key)
  bounds <- case cachedBounds >>= Array.find (\n -> n.node == node) of
    Just entry -> pure entry.bounds
    Nothing -> do
      marker <- find item ".mark" >>= lift <<< Element.getBoundingClientRect
      label <- find item ".label" >>= lift <<< Element.getBoundingClientRect
      pure $ boundsFor { canvas: area, marker, label }
  drawn <- lift $ Ref.new (atRest node)
  native <- lift $ runMaybeT $ find item "a, button"
  pure { node, item, native, bounds, drawn }

controlFor :: NodeElement -> Element
controlFor entry = fromMaybe entry.item entry.native

findNodeElement :: Array NodeElement -> Node -> Maybe NodeElement
findNodeElement nodeElements node = Array.find (\entry -> entry.node == node) nodeElements

prepareConnection ::
  Element ->
  Viewport ->
  Array NodeElement ->
  Connection ->
  MaybeT Effect (Maybe Connection -> Effect Unit)
prepareConnection svg viewport nodeElements connection@{ child, parent } = do
  source <- MaybeT $ pure $ findNodeElement nodeElements parent
  target <- MaybeT $ pure $ findNodeElement nodeElements child
  line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
  drawn <- lift $ Ref.new Nothing
  let
    restLength = distance (offsetFrom source.bounds.marker target.bounds.marker)
    stretchOpacity = connectionOpacity viewport { kind: connectionKind connection, restLength }
    render preview = do
      let
        joining = preview >>= \e ->
          if e.child == child then findNodeElement nodeElements e.parent else Nothing
        origin = fromMaybe source joining
      from <- Ref.read origin.drawn
      to <- Ref.read target.drawn
      previous <- Ref.read drawn
      let
        start@(Position a) = translate origin.bounds.marker from.nodeOffset
        end@(Position b) = translate target.bounds.marker to.nodeOffset
        factor = stretchOpacity (distance (offsetFrom start end))
        visibility = connectionVisibility from.visibility to.visibility
        selected = isJust joining
      when (maybe true (\old -> old.selected /= selected) previous)
        $ setClass line "joining" selected
      when (maybe true (\old -> old.start /= start) previous) do
        drawAttribute line "x1" (show a.x)
        drawAttribute line "y1" (show a.y)
      when (maybe true (\old -> old.end /= end) previous) do
        drawAttribute line "x2" (show b.x)
        drawAttribute line "y2" (show b.y)
      when (maybe true (\old -> old.visibility /= visibility) previous)
        $ setVisibility line visibility
      when (maybe true (\old -> old.factor /= factor) previous)
        $ runEffectFn3 setStylePropertyImpl line "--stretch"
            (if factor == 1.0 then "" else show factor)
      Ref.write (Just { start, end, factor, visibility, selected }) drawn
  lift $ setClass line "care-connection" (parent == Care)
  pure render

positionNode :: NodeElement -> Effect Unit
positionNode { item, bounds } = do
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

scaleNode :: Canvas -> Canvas -> Measured -> NodeElement -> Measured
scaleNode before after old { node, bounds } = do
  let
    Position p = old.bounds.marker
    point =
      Position { x: p.x * (after.width / before.width), y: p.y * (after.height / before.height) }
    labelOffset = offsetFrom old.bounds.marker old.bounds.label.center
    label = bounds.label { center = translate point labelOffset }
  { node, bounds: Geometry.nodeBounds point bounds.radius label }

selectBaseLayout ::
  Canvas ->
  { previousLayout :: Maybe LayoutSnapshot
  , savedLayout :: Maybe LayoutSnapshot
  , rearranged :: Boolean
  , sameConnections :: Boolean
  } ->
  Maybe LayoutSnapshot
selectBaseLayout canvas { previousLayout, savedLayout, rearranged, sameConnections }
  | rearranged = previousLayout
  | not sameConnections = savedLayout
  | otherwise = case savedLayout of
    Just layout
      | layout.canvas == canvas -> savedLayout
    _ -> previousLayout

createView ::
  Element ->
  { viewport :: Viewport, reduced :: Boolean, seed :: Seed, prior :: Maybe View } ->
  Connections ->
  Effect (Maybe View)
createView canvas { viewport, reduced, seed, prior } connections = runMaybeT do
  lift $ setClass canvas "interactive" true
  area@{ width, height } <- lift $ Element.getBoundingClientRect canvas
  svg <- find canvas "svg"
  resetButton <- find canvas "#care button"
  status <- find canvas ".announcement"
  let
    size = { viewport, width, height }
    environment = { viewport, width, height, reduced, gutter: area.left }
    connected edge = edge { parent = fromMaybe edge.parent (parentOf connections edge.child) }
    previousLayout = _.layout <$> prior
    cachedBounds = previousLayout >>= \layout ->
      if layout.canvas == size then Just layout.bounds else Nothing
    rearranged = connections /= original
    sameConnections = maybe false (\view -> view.connections == connections) prior
    -- Care restores the layout visible just before the first edit
    savedLayout = case prior of
      Just view
        | rearranged && view.connections == original -> previousLayout
      _ -> prior >>= _.originalLayout
    baseLayout = selectBaseLayout size { previousLayout, savedLayout, rearranged, sameConnections }
  measured <- for nodes (measureNode canvas area cachedBounds)
  nodeBounds <- lift case baseLayout of
    Just layout
      | layout.canvas == size && (not rearranged || sameConnections) -> pure layout.bounds
    Just layout
      | layout.canvas == size -> arrange Rebalance seed size connections layout.bounds
    Just layout
      | canReuseLayout layout.canvas size -> arrange Rebalance seed size connections
        (Array.zipWith (scaleNode layout.canvas size) layout.bounds measured)
    _ -> arrange Fresh seed size connections $ measured <#> \{ node, bounds } -> { node, bounds }
  let
    layout = { canvas: size, bounds: nodeBounds }
    originalLayout = case savedLayout of
      Just saved
        | saved.canvas.viewport == viewport -> savedLayout
      _
        | not rearranged -> Just layout
      _ -> Nothing
    homes = Array.zipWith (\entry home -> entry { bounds = home.bounds }) measured nodeBounds
  lines <- for mainConnections (prepareConnection svg viewport homes <<< connected)
  destination <- lift $ Ref.new Nothing
  lift do
    for_ homes positionNode
    setClass canvas "rearranged" rearranged
    Element.removeAttribute "disabled" resetButton
    for_ homes \entry@{ node, item, native } -> do
      let
        control = controlFor entry
        options = availableParents connections node
        name = maybe "" (\n -> (describe n).label) (parentOf connections node)
        navigation = "ArrowLeft ArrowRight ArrowUp ArrowDown Home"
      -- Allow arrow focus on static nodes without adding them to the Tab order.
      unless (isJust native)
        $ Element.setAttribute "tabindex" (if Array.null options then "-1" else "0") item
      if Array.null options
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
          markers <- for homes \entry -> do
            pose <- Ref.read entry.drawn
            pure { node: entry.node, marker: translate entry.bounds.marker pose.nodeOffset }
          pure (nearest arrow node markers)
      let
        control = controlFor <$> (target >>= findNodeElement homes)
      for_ (control >>= HTMLElement.fromElement) HTMLElement.focus
    keyboardFocus = runMaybeT do
      item <- find canvas "li:focus-visible, li:has(:focus-visible)"
      key <- lift $ Element.id item
      MaybeT $ pure $ Array.find (\node -> (describe node).key == key) nodes
    origin = Position { x: area.left, y: area.top }
    announce = flip DOM.setTextContent (Element.toNode status)
    beginReturn = setClass canvas "moving" true
    hold node options = do
      beginReturn
      for_ homes \entry -> do
        setClass entry.item "held" (entry.node == node)
        setClass entry.item "available" (Array.elem entry.node options)
    select next = do
      previous <- Ref.read destination
      when (previous /= next) do
        for_ (previous >>= findNodeElement homes) \old -> setClass old.item "destination" false
        for_ (next >>= findNodeElement homes) \new -> setClass new.item "destination" true
        Ref.write next destination
    release = do
      select Nothing
      for_ homes \entry -> do
        setClass entry.item "held" false
        setClass entry.item "available" false
    render preview placements = do
      select (map _.parent preview)
      for_ (Array.zipWith renderNode homes placements) identity
      for_ lines \draw -> draw preview
    rest = do
      release
      setClass canvas "moving" false
      render Nothing (map atRest nodes)
  pure
    { environment
    , layout
    , originalLayout
    , connections
    , moveFocus
    , keyboardFocus
    , origin
    , announce
    , hold
    , release
    , render
    , rest
    , beginReturn
    }
