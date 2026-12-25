module Browser.View (View, createView, setClass) where

import Prelude

import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Graph.Geometry
  (Offset(..), Position(..), distance, offsetFrom, translate, zeroOffset)
import Graph.Layout (Viewport(..))
import Graph.Model (Connection, Node, connectionKind, describe, mainConnections, nodes)
import Hylograph.HATS.Stage (drawAttribute)
import Physics.Simulation (Environment)
import Physics.Spacing
  ( NodeBounds
  , Placement
  , Visibility(..)
  , connectionOpacity
  , connectionVisibility
  , isCovered
  , opacity
  )
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (DOMRect, Element)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..), querySelector)

type View =
  { environment :: Environment
  , nodeBounds :: Array { node :: Node, bounds :: NodeBounds }
  , hold :: Node -> Effect Unit
  , render :: Array Placement -> Effect Unit
  , release :: Effect Unit
  , restore :: Effect Unit
  }

foreign import setStyleProperty :: EffectFn3 Element String String Unit

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

find :: Element -> String -> MaybeT Effect Element
find parent selector = MaybeT $ querySelector (QuerySelector selector) (Element.toParentNode parent)

boundsFor :: { canvas :: DOMRect, marker :: DOMRect, label :: DOMRect } -> NodeBounds
boundsFor { canvas, marker, label } =
  let
    labelPadding = 1.0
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
  runEffectFn3 setStyleProperty element "--visibility" (if level == 1.0 then "" else show level)

renderNode :: Element -> Placement -> Effect Unit
renderNode item { nodeOffset, labelOffset, layer, visibility } = do
  let
    Offset delta = nodeOffset
    Offset shift = labelOffset
    px n = show n <> "px"
    movement = if nodeOffset == zeroOffset then "" else px delta.x <> " " <> px delta.y
    adjustment =
      if labelOffset == zeroOffset
      then ""
      else "translate(" <> px shift.x <> ", " <> px shift.y <> ")"
  runEffectFn3 setStyleProperty item "translate" movement
  runEffectFn3 setStyleProperty item "--label-adjustment" adjustment
  runEffectFn3 setStyleProperty item "--layer" (if layer == 0 then "" else show layer)
  setVisibility item visibility
  setClass item "covered" (isCovered visibility)

type NodeElement = { node :: Node, item :: Element, bounds :: NodeBounds }

measureNode :: Element -> DOMRect -> Node -> MaybeT Effect NodeElement
measureNode canvas area node = do
  item <- find canvas ("#" <> (describe node).key)
  marker <- find item ".mark" >>= lift <<< Element.getBoundingClientRect
  label <- find item ".label" >>= lift <<< Element.getBoundingClientRect
  let
    bounds = boundsFor { canvas: area, marker, label }
  pure { node, item, bounds }

findNodeElement :: Array NodeElement -> Node -> Maybe NodeElement
findNodeElement nodeElements node = Array.find (\entry -> entry.node == node) nodeElements

type ConnectionView =
  { render :: (Node -> Maybe Placement) -> Effect Unit
  , restore :: Effect Unit
  }

prepareConnection ::
  Element -> Viewport -> Array NodeElement -> Connection -> MaybeT Effect ConnectionView
prepareConnection svg viewport nodeElements connection@{ child, parent } = do
  let
    markerFor node = MaybeT $ pure $ _.bounds.marker <$> findNodeElement nodeElements node
  parentMarker <- markerFor parent
  childMarker <- markerFor child
  line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
  original <- for [ "x1", "y1", "x2", "y2" ] \attr -> do
    value <- MaybeT $ Element.getAttribute attr line
    pure $ drawAttribute line attr value
  let
    restLength = distance (offsetFrom parentMarker childMarker)
    stretchOpacity = connectionOpacity viewport { kind: connectionKind connection, restLength }
    render placement = do
      let
        endpoint node marker = case placement node of
          Nothing -> { position: marker, visibility: NoDelay 1.0 }
          Just current -> { position: translate marker current.nodeOffset, visibility: current.visibility }
        from = endpoint parent parentMarker
        to = endpoint child childMarker
        Position start = from.position
        Position end = to.position
        factor = stretchOpacity (distance (offsetFrom from.position to.position))
      setVisibility line (connectionVisibility from.visibility to.visibility)
      drawAttribute line "x1" (show start.x)
      drawAttribute line "y1" (show start.y)
      drawAttribute line "x2" (show end.x)
      drawAttribute line "y2" (show end.y)
      runEffectFn3 setStyleProperty line "--stretch" (if factor == 1.0 then "" else show factor)
    restore = do
      setVisibility line (NoDelay 1.0)
      for_ original identity
      runEffectFn3 setStyleProperty line "--stretch" ""
  pure { render, restore }

-- If anything is missing, leave the static links alone
createView :: Element -> { viewport :: Viewport, reduced :: Boolean } -> Effect (Maybe View)
createView canvas { viewport, reduced } = runMaybeT do
  let
    selector = case viewport of
      Mobile -> ".mobile"
      Desktop -> ".desktop"
  area <- lift $ Element.getBoundingClientRect canvas
  svg <- find canvas selector
  viewBox <- MaybeT $ Element.getAttribute "viewBox" svg
  nodeElements <- for nodes (measureNode canvas area)
  lines <- for mainConnections (prepareConnection svg viewport nodeElements)
  let
    environment = { viewport, reduced, width: area.width, height: area.height, gutter: area.left }
    nodeBounds = nodeElements <#> \{ node, bounds } -> { node, bounds }
    hold node = for_ (findNodeElement nodeElements node) \{ item } -> do
      drawAttribute svg "viewBox" ("0 0 " <> show area.width <> " " <> show area.height)
      setClass canvas "moving" true
      setClass item "held" true
    release = do
      held <- runMaybeT $ find canvas ".held"
      for_ held \item -> setClass item "held" false
    render placements = do
      let
        placement node = Array.find (\entry -> entry.node == node) placements
      for_ nodeElements \{ node, item } -> for_ (placement node) (renderNode item)
      for_ lines \line -> line.render placement
    restore = do
      release
      setClass canvas "moving" false
      for_ nodeElements \{ node, item } -> renderNode item
        { node
        , nodeOffset: zeroOffset
        , labelOffset: zeroOffset
        , layer: 0
        , visibility: NoDelay 1.0
        }
      drawAttribute svg "viewBox" viewBox
      for_ lines _.restore
  pure { environment, nodeBounds, hold, release, render, restore }
