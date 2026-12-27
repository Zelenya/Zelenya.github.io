module Browser.Feedback (Feedback, Discovery(..), create, setClass) where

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
import Graph.Connections (Connections, belongsToBranch, lineage, parentOf, seededOrder)
import Graph.Geometry (Distance(..), addOffsets, distance, limit, offsetFrom, scale)
import Graph.Layout (Measured, Viewport(..))
import Graph.Model (Connection, Kind(..), Node(..), describe, findNode)
import Hylograph.Transition.RAF as RAF
import Hylograph.Transition.Tick (easeInOutSin, easeOutBack)
import Physics.Motion (parentInfluence)
import Physics.Spacing (Located, Placement)
import Random.LCG (Seed)
import Web.DOM.DOMTokenList as Token
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.HTML.Window as Window

foreign import isHiddenImpl :: Effect Boolean

setClass :: Element -> String -> Boolean -> Effect Unit
setClass element name enabled = do
  classes <- Element.classList element
  void $ Token.toggleForce classes name enabled

data Discovery = Exploring | Dragged | Reconnected
  derive (Eq, Ord)

-- Stretch the actual connection without feeding the hint back into the simulation
tug :: Viewport -> Measured -> Measured -> Milliseconds -> Located -> Placement
tug viewport parent project = do
  let
    axis = offsetFrom parent.bounds.marker project.bounds.marker
    reach = case viewport of
      Desktop -> Pixels 9.0
      Mobile -> Pixels 7.0
    pull = limit reach (scale 0.12 axis)
    response = parentInfluence viewport (distance pull)
    stretch t
      | t <= 0.0 || t >= 1250.0 = 0.0
      | t < 670.0 = easeInOutSin (t / 670.0)
      | otherwise = 1.0 - easeOutBack ((t - 670.0) / 580.0)
    shift gain pose = do
      let
        offset = scale gain pull
      pose
        { nodeOffset = addOffsets pose.nodeOffset offset
        , labelOffset = addOffsets pose.labelOffset (scale (-0.7) offset)
        }
  \(Milliseconds age) { node, pose } ->
    if node == project.node
    then shift (stretch age) pose
    else if node == parent.node && node /= Care
    then shift (response * stretch (age - 125.0)) pose
    else pose

type Feedback =
  { highlightPath :: Maybe Node -> Effect Unit
  , highlightBranch :: Node -> Effect Unit
  , tap :: Node -> Effect Unit
  , clearFeedback :: Effect Unit
  , reconnected :: Effect Unit
  , tugAt :: Milliseconds -> Effect (Maybe (Located -> Placement))
  }

create ::
  forall item.
  Window.Window ->
  { connections :: Connections
  , elements :: Array { node :: Node, item :: Element, marker :: Element | item }
  , connectionElements :: Array { line :: Element, edge :: Connection }
  , bounds :: Array Measured
  , viewport :: Viewport
  , discovery :: Ref.Ref Discovery
  , requestFrame :: Effect Unit
  , seed :: Seed
  , reduced :: Boolean
  } ->
  Effect Feedback
create win config = do
  let
    { connections, elements, connectionElements, seed, reduced } = config
    { bounds, viewport, discovery, requestFrame } = config
    nextDelay initial = do
      progress <- Ref.read discovery
      pure case progress of
        Exploring -> Milliseconds $ if initial then 1800.0 else 2500.0
        Dragged -> Milliseconds 4000.0
        Reconnected -> Milliseconds 7000.0
    pulseDuration = Milliseconds 2100.0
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
  activeTug <- Ref.new Nothing
  let
    clearFeedback = do
      Ref.write Nothing activeTug
      cancel <- Ref.read clearCurrent
      cancel
      Ref.write (pure unit) clearCurrent
    schedule (Milliseconds delay) action onCancel = do
      timer <- Timer.setTimeout (Int.round delay) action
      Ref.write (Timer.clearTimeout timer *> onCancel) clearCurrent
    schedulePulse delay = unless reduced do
      hidden <- isHiddenImpl
      unless hidden $ schedule delay pulseNextProject (pure unit)
    startTug node = do
      now <- RAF.performanceNow
      let
        movement = do
          parent <- parentOf connections node >>= findNode bounds
          project <- findNode bounds node
          pure { start: Milliseconds now, draw: tug viewport parent project }
      Ref.write movement activeTug
      requestFrame
    tugAt (Milliseconds now) = do
      movement <- Ref.read activeTug
      pure do
        { start: Milliseconds start, draw } <- movement
        guard (now - start < 1400.0)
        pure (draw (Milliseconds (now - start)))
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
          startTug entry.node
          schedule pulseDuration (clearFeedback *> (nextDelay false >>= schedulePulse))
            (pulse entry.node false)
    activate toggle = do
      clearFeedback
      toggle true
      Ref.write (toggle false) clearCurrent
    highlightPath = case _ of
      Nothing -> clearFeedback *> (nextDelay true >>= schedulePulse)
      Just node -> activate (highlight node)
    -- Touch has no hover exit, so release the highlight after the longest clip
    tap node = do
      clearFeedback
      highlight node true
      schedule (Milliseconds 1700.0) (clearFeedback *> (nextDelay false >>= schedulePulse))
        (highlight node false)
    reconnected = Ref.write Reconnected discovery
    highlightBranch node = do
      Ref.modify_ (max Dragged) discovery
      let
        branchConnections =
          Array.filter (belongsToBranch connections node <<< _.edge.child) connectionElements
      activate \enabled -> for_ branchConnections \{ line } -> setClass line "carried" enabled
  pure { clearFeedback, highlightPath, highlightBranch, tap, reconnected, tugAt }
