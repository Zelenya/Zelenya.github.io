module Browser.Feedback (Feedback, create, setClass) where

import Prelude

import Control.Alternative (guard)
import Control.Monad.Maybe.Trans (lift, runMaybeT)
import Data.Array as Array
import Data.Foldable (for_, oneOfMap)
import Data.Function (on)
import Data.Int as Int
import Data.Maybe (Maybe(..))
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Timer as Timer
import Graph.Connections (Connections, belongsToBranch, lineage, seededOrder)
import Graph.Model (Connection, Node(Care), findNode, isProject)
import Random.LCG (Seed, randomSeed, unSeed)
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..))
import Web.HTML.Window as Window

foreign import isHiddenImpl :: Effect Boolean

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

type Feedback =
  { highlightPath :: Maybe Node -> Effect Unit
  , highlightBranch :: Node -> Effect Unit
  , tap :: Node -> Effect Unit
  , clearFeedback :: Effect Unit
  }

create ::
  forall item.
  Window.Window ->
  { canvas :: Element
  , connections :: Connections
  , elements :: Array { node :: Node, item :: Element, marker :: Element | item }
  , connectionElements :: Array { line :: Element, edge :: Connection }
  , seed :: Seed
  , reduced :: Boolean
  , firstIdle :: Ref.Ref Boolean
  } ->
  Effect Feedback
create win config = do
  let
    { connections, elements, connectionElements, seed, reduced } = config
    -- Idle playback gives Care a short lead before the project drawing starts.
    idleDuration = Milliseconds 1900.0
    tapDuration = Milliseconds 1700.0
    viewportMargin = 12.0
    projects = (seededOrder seed (Array.filter (isProject <<< _.node) elements)).order
    moveToEnd entry order = Array.snoc (Array.deleteBy (eq `on` _.node) entry order) entry
    playProject entry enabled = do
      setClass entry.item "playing" enabled
      for_ (findNode elements Care) \care -> setClass care.item "playing" enabled
      for_ connectionElements \{ edge, line } ->
        when (edge.child == entry.node) $ setClass line "playing" enabled
    highlight node enabled = do
      let
        path = lineage connections node
      for_ (findNode elements node) \entry -> setClass entry.item "traced" enabled
      for_ connectionElements \{ edge, line } ->
        when (edge.parent == node || Array.elem edge.child path) $ setClass line "traced" enabled
  -- A new gesture cancels the previous timer and clears its highlights
  clearCurrent <- Ref.new (pure unit)
  projectQueue <- Ref.new projects
  let
    clearFeedback = do
      cancel <- Ref.read clearCurrent
      cancel
      Ref.write (pure unit) clearCurrent
    schedule (Milliseconds delay) action onCancel = do
      timer <- Timer.setTimeout (Int.round delay) action
      Ref.write (Timer.clearTimeout timer *> onCancel) clearCurrent
    -- Measure the interval between starts, including time spent playing the drawing
    scheduleNext (Milliseconds elapsed) = unless reduced do
      hidden <- isHiddenImpl
      -- Scroll and focus can restore feedback while a scene is still active
      busy <- Element.matches (QuerySelector ".moving, .exploring-art, .exploring-play, .pencil")
        config.canvas
      unless (hidden || busy) do
        first <- Ref.read config.firstIdle
        interval <-
          if first
          then pure 2000.0
          else do
            sample <- randomSeed
            pure $ 4000.0 + Int.toNumber (unSeed sample `mod` 2001)
        schedule (Milliseconds (interval - elapsed)) playNextProject (pure unit)
    playNextProject = do
      height <- Int.toNumber <$> Window.innerHeight win
      order <- Ref.read projectQueue
      let
        visibleProject entry = do
          rect <- lift $ Element.getBoundingClientRect entry.marker
          guard (rect.top > viewportMargin && rect.bottom < height - viewportMargin)
          pure entry
      runMaybeT (oneOfMap visibleProject order) >>= case _ of
        Nothing -> scheduleNext mempty
        Just entry -> do
          Ref.write false config.firstIdle
          Ref.write (moveToEnd entry order) projectQueue
          playProject entry true
          schedule idleDuration (clearFeedback *> scheduleNext idleDuration)
            (playProject entry false)
    activate toggle = do
      clearFeedback
      toggle true
      Ref.write (toggle false) clearCurrent
    highlightPath = case _ of
      Nothing -> clearFeedback *> scheduleNext mempty
      Just node -> activate (highlight node)
    -- Touch has no hover exit, so release the highlight after the longest clip
    tap node = do
      clearFeedback
      highlight node true
      schedule tapDuration (clearFeedback *> scheduleNext mempty) (highlight node false)
    highlightBranch node = do
      let
        branchConnections =
          Array.filter (belongsToBranch connections node <<< _.edge.child) connectionElements
      activate \enabled -> for_ branchConnections \{ line } -> setClass line "carried" enabled
  pure { clearFeedback, highlightPath, highlightBranch, tap }
