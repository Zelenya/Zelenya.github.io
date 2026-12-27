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
import Graph.Model (Connection, Kind(..), Node(..), describe, findNode)
import Random.LCG (Seed)
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.HTML.HTMLDocument as Document
import Web.HTML.HTMLDocument.VisibilityState (VisibilityState(..))
import Web.HTML.Window as Window

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

type Feedback =
  { highlightPath :: Maybe Node -> Effect Unit
  , highlightBranch :: Node -> Effect Unit
  , clearFeedback :: Effect Unit
  }

create ::
  forall item.
  Window.Window ->
  { connections :: Connections
  , elements :: Array { node :: Node, item :: Element, marker :: Element | item }
  , connectionElements :: Array { line :: Element, edge :: Connection }
  , seed :: Seed
  , reduced :: Boolean
  } ->
  Effect Feedback
create win { connections, elements, connectionElements, seed, reduced } = do
  doc <- Window.document win
  let
    initialDelay = Milliseconds 2600.0
    pulseDuration = Milliseconds 2100.0
    betweenPulses = Milliseconds 4400.0
    retryDelay = Milliseconds 6000.0
    viewportMargin = 12.0
    isProject { node } = case (describe node).kind of
      Project _ -> true
      Concept -> false
      CareRoot -> false
      Link _ -> false
      Contact -> false
    projects = (seededOrder seed (Array.filter isProject elements)).order
    moveToEnd entry order = Array.snoc (Array.deleteBy (eq `on` _.node) entry order) entry
    highlight node enabled = do
      let
        path = lineage connections node
      for_ (findNode elements node) \entry -> setClass entry.item "traced" enabled
      for_ connectionElements \{ edge, line } ->
        when (edge.parent == node || Array.elem edge.child path) $ setClass line "traced" enabled
    pulse node enabled = do
      for_ [ Care, node ] \key -> for_ (findNode elements key) \entry ->
        setClass entry.item "pulse" enabled
      for_ connectionElements \{ edge, line } ->
        when (edge.child == node) $ setClass line "pulse" enabled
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
    schedulePulse delay = unless reduced do
      visible <- Document.visibilityState doc
      when (visible == Visible) $ schedule delay pulseNextProject (pure unit)
    pulseNextProject = do
      height <- Int.toNumber <$> Window.innerHeight win
      order <- Ref.read projectQueue
      let
        visibleProject entry = do
          rect <- lift $ Element.getBoundingClientRect entry.marker
          guard (rect.top > viewportMargin && rect.bottom < height - viewportMargin)
          pure entry
      runMaybeT (oneOfMap visibleProject order) >>= case _ of
        Nothing -> schedulePulse retryDelay
        Just entry -> do
          Ref.write (moveToEnd entry order) projectQueue
          pulse entry.node true
          schedule pulseDuration (clearFeedback *> schedulePulse betweenPulses)
            (pulse entry.node false)
    activate toggle = do
      clearFeedback
      toggle true
      Ref.write (toggle false) clearCurrent
    highlightPath = case _ of
      Nothing -> clearFeedback *> schedulePulse initialDelay
      Just node -> activate (highlight node)
    highlightBranch node = do
      let
        branchConnections =
          Array.filter (belongsToBranch connections node <<< _.edge.child) connectionElements
      activate \enabled -> for_ branchConnections \{ line } -> setClass line "carried" enabled
  pure { clearFeedback, highlightPath, highlightBranch }
