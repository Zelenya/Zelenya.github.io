module Browser.Page
  ( Page
  , Bindings
  , NodeElement
  , LineElement
  , LinePose
  , Feedback
  , Cleanup
  , bindPage
  , bindings
  , atRest
  , focusTarget
  , itemFor
  , lineFor
  , enable
  , find
  , identify
  , setClass
  , clear
  , schedule
  , feedback
  )
  where

import Prelude

import Control.Alternative (guard)
import Control.Monad.Maybe.Trans (MaybeT(..), lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_, oneOfMap)
import Data.Function (on)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (for)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Timer as Timer
import Graph.Connections
  (Connections, availableParents, belongsToBranch, edges, lineage, original, parentOf, seededOrder)
import Graph.Geometry (Position, zeroOffset)
import Graph.Model (Node(..), describe, findNode, isProject, nodeForKey, nodes)
import Physics.Spacing (Placement, Visibility(..))
import Random.LCG (Seed, randomSeed, unSeed)
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.Node as DOM
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.HTML.Window as Window

foreign import isHiddenImpl :: Effect Boolean

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

find :: Element -> String -> MaybeT Effect Element
find parent selector = MaybeT $ querySelector (QuerySelector selector) (Element.toParentNode parent)

identify :: Element -> MaybeT Effect Node
identify item = MaybeT $ nodeForKey <$> Element.id item

type NodeElement =
  { node :: Node
  , item :: Element
  , native :: Maybe Element
  , marker :: Element
  , label :: Element
  , drawn :: Ref.Ref Placement
  }

atRest :: Placement
atRest = { nodeOffset: rest, labelOffset: rest, layer: 0, visibility: NoDelay 1.0, ring: Nothing }
  where
  rest = zeroOffset

type LinePose =
  { start :: Position, end :: Position, alpha :: Number, level :: Visibility, joined :: Boolean }

type LineElement = { child :: Node, line :: Element, drawn :: Ref.Ref (Maybe LinePose) }

-- Only bindPage can construct a page with every marker and line present.
newtype Page = Page { dom :: Bindings, firstIdle :: Ref.Ref Boolean }

bindings :: Page -> Bindings
bindings (Page page) = page.dom

type Bindings =
  { canvas :: Element
  , svg :: Element
  , careButton :: Element
  , announce :: String -> Effect Unit
  , elements :: Array NodeElement
  , lines :: Array LineElement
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
    dom = { canvas, svg, careButton, announce: announce status, elements, lines }
  pure $ Page { dom, firstIdle }
  where
  announce status = flip DOM.setTextContent (Element.toNode status)
  bindNode node = do
    item <- find canvas ("#" <> (describe node).key)
    marker <- find item ".mark"
    label <- find item ".label"
    native <- lift $ runMaybeT $ find item "a, button"
    drawn <- lift $ Ref.new atRest
    pure { node, item, marker, label, native, drawn }

  bindLine svg { child } = ado
    line <- find svg ("line[data-child=\"" <> (describe child).key <> "\"]")
    drawn <- lift $ Ref.new Nothing
    in { child, line, drawn }

focusTarget :: NodeElement -> Element
focusTarget entry = fromMaybe entry.item entry.native

itemFor :: Page -> Node -> Maybe Element
itemFor page node = _.item <$> findNode (bindings page).elements node

lineFor :: Page -> Node -> Maybe Element
lineFor page node = _.line <$> Array.find (_.child >>> eq node) (bindings page).lines

enable :: Page -> Connections -> Effect Unit
enable page connections = do
  Element.setAttribute "aria-description" "Control or Command + Z to undo. Add Shift to redo."
    careButton
  Element.removeAttribute "disabled" careButton
  for_ elements configure
  where
  { careButton, elements } = bindings page
  configure entry@{ node, native } = do
    -- Allow arrow focus on static nodes without adding them to the Tab order
    unless (isJust native) $ set "tabindex" (if editable then "0" else "-1")
    -- WebKit can skip native buttons in its default Tab order
    when (node == Art || node == Play) do
      set "tabindex" "0"
      Element.removeAttribute "disabled" (focusTarget entry)
    when (node == Play) $ set "aria-label" playLabel
    set "aria-keyshortcuts" shortcuts
    for_ (parentOf connections node) \parent ->
      set "aria-description" ("Connected to " <> (describe parent).label <> hint)
    where
    set name value = Element.setAttribute name value (focusTarget entry)
    playLabel
      | parentOf connections JustDraw == Just Art = "Play, replay Just Draw’s landing"
      | otherwise = "Play, bounce between projects"
    editable = not (Array.null (availableParents connections node))
    hint = if editable then ". Shift and left or right arrow to reconnect." else ""
    navigation = "ArrowLeft ArrowRight ArrowUp ArrowDown Home"
    shortcuts = if editable then navigation <> " Shift+ArrowLeft Shift+ArrowRight" else navigation

-- A scene can be replaced before its timer fires. Always undo its visible effects.
type Cleanup = Ref.Ref (Effect Unit)

clear :: Cleanup -> Effect Unit
clear ref = join (Ref.read ref) *> Ref.write (pure unit) ref

schedule :: Cleanup -> Int -> Effect Unit -> Effect Unit -> Effect Unit
schedule ref delay action undo = do
  timer <- Timer.setTimeout delay action
  Ref.write (Timer.clearTimeout timer *> undo) ref

type Feedback =
  { highlightPath :: Maybe Node -> Effect Unit
  , highlightBranch :: Node -> Effect Unit
  , tap :: Node -> Effect Unit
  , clearFeedback :: Effect Unit
  }

feedback :: Page -> Window.Window -> Seed -> Boolean -> Connections -> Effect Feedback
feedback page@(Page { firstIdle }) win seed reduced connections = do
  -- A new gesture cancels the previous timer and clears its highlights
  clearCurrent <- Ref.new (pure unit)
  projectQueue <- Ref.new projects
  let
    clearFeedback = clear clearCurrent
    after = schedule clearCurrent
    flash duration elapsed toggle = do
      toggle true
      after duration (clearFeedback *> scheduleNext elapsed) (toggle false)
    -- Measure the interval between starts, including time spent playing the drawing
    scheduleNext elapsed = unless reduced do
      hidden <- isHiddenImpl
      -- Scroll and focus can restore feedback while a scene is still active
      busy <-
        Element.matches (QuerySelector ".moving, .exploring-art, .exploring-play, .pencil") canvas
      unless (hidden || busy) do
        first <- Ref.read firstIdle
        interval <- if first then pure 2000 else jitter <$> randomSeed
        after (interval - elapsed) playNextProject (pure unit)
    playNextProject = do
      height <- Int.toNumber <$> Window.innerHeight win
      order <- Ref.read projectQueue
      let
        visibleProject entry = do
          rect <- lift $ Element.getBoundingClientRect entry.marker
          guard (rect.top > 12.0 && rect.bottom < height - 12.0)
          pure entry
      runMaybeT (oneOfMap visibleProject order) >>= case _ of
        Nothing -> scheduleNext 0
        Just entry -> do
          Ref.write false firstIdle
          Ref.write (moveToEnd entry order) projectQueue
          flash idleDuration idleDuration (playProject entry)
    activate toggle = clearFeedback *> toggle true *> Ref.write (toggle false) clearCurrent
    highlightPath = case _ of
      Nothing -> clearFeedback *> scheduleNext 0
      Just node -> activate (highlight node)
    -- Touch has no hover exit, so release the highlight after the longest clip
    tap node = clearFeedback *> flash 1700 0 (highlight node)
    highlightBranch node =
      activate $ toggleLines "carried" (belongsToBranch connections node <<< _.child)
  pure { clearFeedback, highlightPath, highlightBranch, tap }
  where
  { canvas, elements, lines } = bindings page
  -- Idle playback gives Care a short lead before the project drawing starts.
  idleDuration = 1900
  jitter sample = 4000 + unSeed sample `mod` 2001
  projects = (seededOrder seed (Array.filter (isProject <<< _.node) elements)).order
  moveToEnd entry order = Array.snoc (Array.deleteBy (eq `on` _.node) entry order) entry
  links = Array.zipWith (\edge { line } -> { edge, line }) (edges connections) lines
  toggleLines name matches enabled = for_ links \{ edge, line } ->
    when (matches edge) $ setClass line name enabled
  playProject entry enabled = do
    for_ [ entry.node, Care ] \node -> mark node "playing" enabled
    toggleLines "playing" (_.child >>> eq entry.node) enabled
  mark node name enabled = for_ (itemFor page node) \item -> setClass item name enabled
  highlight node enabled = do
    mark node "traced" enabled
    toggleLines "traced" traced enabled
    where
    path = lineage connections node
    traced edge = edge.parent == node || Array.elem edge.child path
