module Browser.View (View, createView, setClass) where

import Prelude

import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Graph.Connections (Connections, availableParents, original, parentOf)
import Graph.Geometry (Offset(..), Position(..), distance, offsetFrom, translate, zeroOffset)
import Graph.Layout (Viewport(..))
import Graph.Model (Connection, Node(..), connectionKind, describe, mainConnections, nodes)
import Hylograph.HATS.Stage (drawAttribute)
import Physics.BranchLayout (Reconnection, arrange)
import Physics.Simulation (Environment)
import Physics.Spacing
  ( Measured
  , NodeBounds
  , Placement
  , Visibility(..)
  , connectionOpacity
  , connectionVisibility
  , isCovered
  , labelPadding
  , opacity
  )
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (DOMRect, Element)
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..), querySelector)

type View =
  { environment :: Environment
  , nodeBounds :: Array Measured
  , origin :: Position
  , keyboardFocus :: Effect (Maybe Node)
  , announce :: String -> Effect Unit
  , rest :: Effect Unit
  , beginReturn :: Effect Unit
  , hold :: Node -> Array Node -> Effect Unit
  , render :: Maybe Connection -> Array Placement -> Effect Unit
  , release :: Effect Unit
  , restore :: Effect Unit
  }

foreign import setStylePropertyImpl :: EffectFn3 Element String String Unit

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

find :: Element -> String -> MaybeT Effect Element
find parent selector = MaybeT $ querySelector (QuerySelector selector) (Element.toParentNode parent)

boundsFor :: { canvas :: DOMRect, marker :: DOMRect, label :: DOMRect } -> NodeBounds
boundsFor { canvas, marker, label } =
  let
    left = min marker.left label.left
    right = max marker.right label.right
    top = min marker.top label.top
    bottom = max marker.bottom label.bottom
    center ::
      forall r. { left :: Number, right :: Number, top :: Number, bottom :: Number | r } -> Position
    center rect = Position
      { x: (rect.left + rect.right) / 2.0 - canvas.left
      , y: (rect.top + rect.bottom) / 2.0 - canvas.top
      }
  in
    { marker: center marker
    , radius: marker.width / 2.0
    , label:
        { center: center label
        , halfWidth: (label.right - label.left) / 2.0 + labelPadding
        , halfHeight: (label.bottom - label.top) / 2.0 + labelPadding
        }
    , footprint:
        { center: center { left, right, top, bottom }
        , halfWidth: (right - left) / 2.0
        , halfHeight: (bottom - top) / 2.0
        }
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
  { node :: Node, item :: Element, bounds :: NodeBounds, drawn :: Ref.Ref Placement }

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

measureNode :: Element -> DOMRect -> Node -> MaybeT Effect NodeElement
measureNode canvas area node = do
  item <- find canvas ("#" <> (describe node).key)
  marker <- find item ".mark" >>= lift <<< Element.getBoundingClientRect
  label <- find item ".label" >>= lift <<< Element.getBoundingClientRect
  drawn <- lift $ Ref.new (atRest node)
  let
    bounds = boundsFor { canvas: area, marker, label }
  pure { node, item, bounds, drawn }

findNodeElement :: Array NodeElement -> Node -> Maybe NodeElement
findNodeElement nodeElements node = Array.find (\entry -> entry.node == node) nodeElements

type ConnectionView = { render :: Maybe Connection -> Effect Unit, restore :: Effect Unit }

prepareConnection ::
  Element ->
  Viewport ->
  Array NodeElement ->
  Array Measured ->
  Connection ->
  MaybeT Effect ConnectionView
prepareConnection svg viewport nodeElements measured connection@{ child, parent } = do
  source <- MaybeT $ pure $ findNodeElement nodeElements parent
  target <- MaybeT $ pure $ findNodeElement nodeElements child
  line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
  drawn <- lift $ Ref.new Nothing
  original <- for [ "x1", "y1", "x2", "y2" ] \attr -> do
    value <- MaybeT $ Element.getAttribute attr line
    pure $ drawAttribute line attr value
  let
    resting entry = fromMaybe entry.bounds.marker
      $ _.bounds.marker
      <$> Array.find (\n -> n.node == entry.node) measured
    restLength = distance (offsetFrom (resting source) (resting target))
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
      -- On the first frame even stationary endpoints switch from viewBox units to CSS pixels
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
    restore = do
      setClass line "joining" false
      setClass line "care-connection" ((describe child).mainParent == Just Care)
      Ref.write Nothing drawn
      setVisibility line (NoDelay 1.0)
      for_ original identity
      runEffectFn3 setStylePropertyImpl line "--stretch" ""
  lift $ setClass line "care-connection" (parent == Care)
  pure { render, restore }

-- If anything is missing, leave the static links alone
createView ::
  Element ->
  { viewport :: Viewport, reduced :: Boolean } ->
  Connections ->
  Maybe Reconnection ->
  Effect (Maybe View)
createView canvas { viewport, reduced } connections reconnection = runMaybeT do
  let
    selector = case viewport of
      Mobile -> ".mobile"
      Desktop -> ".desktop"
  area <- lift $ Element.getBoundingClientRect canvas
  svg <- find canvas selector
  viewBox <- MaybeT $ Element.getAttribute "viewBox" svg
  resetButton <- find canvas "#care button"
  status <- find canvas ".announcement"
  homes <- for nodes (measureNode canvas area)
  let
    environment = { viewport, reduced, width: area.width, height: area.height, gutter: area.left }
    nodeBounds =
      arrange environment connections reconnection (homes <#> \{ node, bounds } -> { node, bounds })
    connected edge = edge { parent = fromMaybe edge.parent (parentOf connections edge.child) }
  lines <- for mainConnections (prepareConnection svg viewport homes nodeBounds <<< connected)
  usingPixels <- lift $ Ref.new false
  destination <- lift $ Ref.new Nothing
  lift do
    setClass canvas "rearranged" (connections /= original)
    Element.removeAttribute "disabled" resetButton
    for_ homes \{ node, item } -> do
      let
        options = availableParents connections node
        parent = parentOf connections node
      link <- runMaybeT $ find item "a"
      let
        control = fromMaybe item link
        name = fromMaybe "" (map (\n -> (describe n).label) parent)
      if Array.null options
      then do
        Element.removeAttribute "tabindex" item
        Element.removeAttribute "aria-keyshortcuts" control
        Element.removeAttribute "aria-description" control
      else do
        unless (isJust link) $ Element.setAttribute "tabindex" "0" item
        Element.setAttribute "aria-keyshortcuts" "Shift+ArrowLeft Shift+ArrowRight" control
        Element.setAttribute "aria-description"
          ("Connected to " <> name <> ". Shift and left or right arrow to reconnect.") control
  let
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
    -- DOM translations are relative to the authored layout even after a drop
    paint home current pose =
      let
        marker = translate current.bounds.marker pose.nodeOffset
        nodeOffset = offsetFrom home.bounds.marker marker
        label = translate (translate current.bounds.label.center pose.nodeOffset) pose.labelOffset
        labelOffset = offsetFrom (translate home.bounds.label.center nodeOffset) label
      in
        renderNode home (pose { nodeOffset = nodeOffset, labelOffset = labelOffset })
    painters =
      if connections == original then map renderNode homes else Array.zipWith paint homes nodeBounds
    render preview placements = do
      active <- Ref.read usingPixels
      unless active do
        drawAttribute svg "viewBox" ("0 0 " <> show area.width <> " " <> show area.height)
        Ref.write true usingPixels
      select (map _.parent preview)
      for_ (Array.zipWith ($) painters placements) identity
      for_ lines \line -> line.render preview
    restore = do
      release
      setClass canvas "moving" false
      for_ homes \entry -> renderNode entry (atRest entry.node)
      drawAttribute svg "viewBox" viewBox
      Ref.write false usingPixels
      for_ lines _.restore
    rest =
      if connections == original
      then restore
      else do
        release
        setClass canvas "moving" false
        render Nothing (map atRest nodes)
  pure
    { environment
    , keyboardFocus
    , origin
    , nodeBounds
    , announce
    , hold
    , release
    , render
    , restore
    , rest
    , beginReturn
    }
