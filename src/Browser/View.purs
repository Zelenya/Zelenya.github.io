module Browser.View (View, Drawing, Settings, setStyle, createView) where

import Prelude

import Browser.Page (Feedback, Page, NodeElement, atRest, find, setClass)
import Browser.Page as Page
import Control.Alt ((<|>))
import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (foldMap, for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Number (abs)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn3, runEffectFn3)
import Graph.Connections (Connections, edges, original, parentOf, lineage)
import Graph.Geometry (Distance(..), Offset(..), Position(..))
import Graph.Geometry as Geometry
import Graph.Layout (Canvas, Measured, Viewport)
import Graph.Model (findNode, Connection, Node(..), nodeForKey)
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
  , page :: Page
  , restoreFeedback :: Effect Unit
  , localPoint :: Position -> Distance -> Position
  , moveFocus :: Node -> FocusMove -> Effect Unit
  , revealFocus :: Effect Unit
  , invite :: Boolean -> Effect Unit
  , rest :: Effect Unit
  , beginReturn :: Effect Unit
  , hold :: Node -> Array Node -> Effect Unit
  , render :: Maybe Connection -> Array Placement -> Effect Unit
  , release :: Effect Unit
  }

foreign import setStylePropertyImpl :: EffectFn3 Element String String Unit

setStyle :: Element -> String -> String -> Effect Unit
setStyle = runEffectFn3 setStylePropertyImpl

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

renderNode :: NodeElement -> Placement -> Effect Unit
renderNode { item, drawn } next@{ nodeOffset, labelOffset, layer, visibility } = do
  previous <- Ref.read drawn
  offset "translate" (\x y -> x <> " " <> y) previous.nodeOffset nodeOffset
  offset "--label-adjustment" (\x y -> "translate(" <> x <> ", " <> y <> ")") previous.labelOffset
    labelOffset
  when (previous.layer /= layer) do
    style "--layer" (if layer == 0 then "" else show layer)
    setClass item "destination" (layer == Magnet.destinationLayer)
    when (previous.layer == Magnet.destinationLayer) $ style "--lean" ""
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
  style = setStyle item
  offset name fmt prev nextOffset@(Offset { x, y }) = when (prev /= nextOffset)
    $ style name (if nextOffset == Geometry.zeroOffset then "" else fmt (px x) (px y))

type Endpoint = { node :: Node, marker :: Position, item :: Element, drawn :: Ref.Ref Placement }

prepareEntrance :: Array Endpoint -> Element -> Endpoint -> Endpoint -> Effect Unit
prepareEntrance endpoints line source target = do
  setStyle line "transform-origin" (show start.x <> "px " <> show start.y <> "px")
  setStyle target.item "--drift" ("translate(" <> show drift.x <> "px," <> show drift.y <> "px)")
  setStyle line "--travel" (time duration)
  unless (source.node == Jay) do
    branchTime line "--departure" departure
    branchTime target.item "--arrival" (departure <> duration)
  where
  Position start = source.marker
  vector = Geometry.offsetFrom source.marker target.marker
  Offset drift = Geometry.limit (Pixels 10.0) (Geometry.scale (-0.09) vector)
  pace :: Node -> Offset -> { stagger :: Milliseconds, duration :: Milliseconds }
  pace parent movement@(Offset delta) =
    { stagger:
        Milliseconds $ if parent == Care then 45.0 * (1.0 + delta.y / max 1.0 length) else 0.0
    , duration: Milliseconds (min 170.0 (70.0 + length * 0.36))
    }
    where
    Pixels length = Geometry.distance movement
  { stagger, duration } = pace source.node vector
  time (Milliseconds ms) = show ms <> "ms"
  branchTime element name delay =
    setStyle element name ("calc(var(--branch-start) + " <> time delay <> ")")
  -- Overlap strokes at junctions and fan out the lines from Care.
  departure = stagger <> foldMap travel (lineage original source.node)
  travel child = fromMaybe mempty do
    parent <- parentOf original child
    from <- findNode endpoints parent
    to <- findNode endpoints child
    let
      { stagger: delay, duration: Milliseconds ms } =
        pace parent (Geometry.offsetFrom from.marker to.marker)
    pure (delay <> Milliseconds (ms * 0.75))

-- Let the marker meet the dragged node without shifting its label or the hit test
leanToward :: Element -> Position -> Position -> Effect Unit
leanToward item marker held = setStyle item "--lean" (axis pull.x <> " " <> axis pull.y)
  where
  goal = Magnet.attract marker held
  Offset pull = Geometry.scale 0.55 (Geometry.offsetFrom marker goal)
  axis n = "calc(-50% + " <> show n <> "px)"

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

type Settings =
  { viewport :: Viewport, reduced :: Boolean, seed :: Seed, previousGraph :: Connections }

createView :: Window.Window -> Page -> Settings -> Maybe Drawing -> Effect (Maybe View)
createView win page settings requested = runMaybeT do
  initialScroll <- lift $ Window.scrollY win
  lift $ setClass canvas "interactive" true
  lift $ setClass canvas "restored" false
  area@{ width, height } <- lift $ Element.getBoundingClientRect canvas
  drawing <- lift $ layout area { viewport, width, height }
  prepare area initialScroll drawing
  where
  { viewport, reduced, seed, previousGraph } = settings
  { canvas, elements, careButton, lines } = Page.bindings page

  -- Current and restore positions always share the same canvas and measurements
  layout :: DOMRect -> Canvas -> Effect Drawing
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
    close x y = abs (y / x - 1.0) < 0.15
    reusable :: Canvas -> Boolean
    reusable old =
      old.viewport == viewport && close old.width size.width && close old.height size.height
    scaleNode :: Canvas -> Measured -> Measured -> Measured
    scaleNode before old { node, bounds } =
      { node, bounds: Geometry.nodeBounds point bounds.radius label }
      where
      Position p = old.bounds.marker
      point =
        Position { x: p.x * (size.width / before.width), y: p.y * (size.height / before.height) }
      offset = Geometry.offsetFrom old.bounds.marker old.bounds.label.center
      label = bounds.label { center = Geometry.translate point offset }
    fit measured connections getBounds = case requested of
      Just current
        | reusable current.canvas -> arrange Rebalance seed size connections
          (Array.zipWith (scaleNode current.canvas) (getBounds current) measured)
      _ -> arrange Fresh seed size connections measured

  prepare :: DOMRect -> Number -> Drawing -> MaybeT Effect View
  prepare area initialScroll drawing = do
    -- Both arrays follow the authored child order, even after a reconnection
    renderLines <- Array.zipWithA prepareConnection lines links
    feedback <- lift $ Page.feedback page win seed reduced connections
    lift do
      setClass canvas "rearranged" rearranged
      void $ Array.zipWithA positionNode elements nodeBounds
      invite false
      Page.enable page connections
    pure
      { environment
      , drawing
      , rearranged
      , feedback
      , page
      , restoreFeedback: restoreFeedback feedback
      , moveFocus
      , revealFocus
      , localPoint
      , invite
      , hold: hold feedback
      , release: feedback.clearFeedback *> clearDrag
      , render: render renderLines
      , rest: rest renderLines
      , beginReturn
      }
    where
    environment = { viewport, width: area.width, height: area.height, reduced, gutter: area.left }
    { connections, bounds: nodeBounds, originalBounds } = drawing
    rearranged = connections /= original || nodeBounds /= originalBounds
    invite enabled = do
      setClass canvas "play-ready" enabled
      Element.setAttribute "aria-label" ("Care — " <> action) careButton
      Element.setAttribute "title" action careButton
      for_ (Page.itemFor page Art) \art -> Element.setAttribute "aria-label" artLabel art
      where
      artLabel = if enabled then "Art, connect Just Draw" else "Art, trace drawing projects"
      action
        | enabled = "Connect Just Draw to Art"
        | rearranged = "Return to original connections"
        | otherwise = "Shuffle connections"
    links = edges connections
    changedConnections = Array.mapMaybe changedConnection links
    changedConnection { parent, child }
      | parentOf previousGraph child == Just parent = Nothing
      | otherwise = { item: _, line: _ } <$> Page.itemFor page parent <*> Page.lineFor page child
    endpoint { item, drawn } { node, bounds } = { node, item, marker: bounds.marker, drawn }
    endpoints = Array.zipWith endpoint elements nodeBounds

    prepareConnection ::
      Page.LineElement -> Connection -> MaybeT Effect (Maybe Connection -> Effect Unit)
    prepareConnection { line, drawn } { child, parent } = do
      source <- MaybeT $ pure $ findNode endpoints parent
      target <- MaybeT $ pure $ findNode endpoints child
      lift do
        setClass line "care-connection" fromCare
        unless (reduced || isJust requested) $ prepareEntrance endpoints line source target
        let
          restLength = Geometry.distanceBetween source.marker target.marker
          stretch = Spacing.connectionOpacity viewport fromCare restLength
        pure \preview -> do
          let
            joining = preview >>= \e ->
              if e.child == child then findNode endpoints e.parent else Nothing
            origin = fromMaybe source joining
            joined = isJust joining
          from <- Ref.read origin.drawn
          to <- Ref.read target.drawn
          previous <- Ref.read drawn
          let
            start = Geometry.translate origin.marker from.nodeOffset
            end = Geometry.translate target.marker to.nodeOffset
            visibility = Spacing.connectionVisibility from.visibility to.visibility
            alpha = stretch (Geometry.distanceBetween start end)
            next = { start, end, joined, alpha, level: visibility }
            changed :: forall a. Eq a => (Page.LinePose -> a) -> Boolean
            changed get = maybe true (\old -> get old /= get next) previous
          when (joined && not reduced && origin.node /= Care) $ leanToward origin.item start end
          when (changed _.joined) $ setClass line "joining" joined
          when (changed _.start) $ point "1" start
          when (changed _.end) $ point "2" end
          when (changed _.level) $ setVisibility line visibility
          when (changed _.alpha)
            $ setStyle line "--stretch" (if alpha == 1.0 then "" else show alpha)
          Ref.write (Just next) drawn
      where
      fromCare = parent == Care
      point suffix (Position p) = do
        Element.setAttribute ("x" <> suffix) (show p.x) line
        Element.setAttribute ("y" <> suffix) (show p.y) line

    moveFocus node direction = do
      target <- case direction of
        Home -> pure (Just Care)
        Towards arrow -> do
          markers <- for endpoints \entry -> do
            pose <- Ref.read entry.drawn
            pure { node: entry.node, marker: Geometry.translate entry.marker pose.nodeOffset }
          pure (nearest arrow node markers)
      for_ (target >>= findNode elements >>= HTMLElement.fromElement <<< Page.focusTarget)
        HTMLElement.focus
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
      void $ Array.zipWithA renderNode elements placements
      for_ renderLines \draw -> draw preview
    rest renderLines = do
      highlightReconnections false
      clearDrag
      setClass canvas "moving" false
      render renderLines Nothing (Array.replicate (Array.length elements) atRest)
