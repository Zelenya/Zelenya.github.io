module Browser.Gesture
  ( Press
  , GrabTarget(..)
  , Intent(..)
  , Drag
  , elapsedSince
  , isTouch
  , intent
  , swipeDirection
  , startDrag
  , shouldMove
  , trackMovement
  , dragOffset
  , autoScroll
  )
  where

import Prelude

import Control.Alternative (guard)
import Data.Maybe (Maybe)
import Data.Number (abs, exp)
import Data.Time.Duration (Milliseconds(..))
import Graph.Geometry (Distance(..), Offset(..), Position(..), distance, offsetFrom)
import Graph.History as History
import Hylograph.Transition.RAF (Timestamp)
import Web.PointerEvent.PointerEvent (PointerId, PointerType(..))

data GrabTarget = Marker | Label
  derive (Eq)

type Press =
  { pointerId :: PointerId
  , input :: PointerType
  , target :: GrabTarget
  , start :: Position
  , startScrollY :: Distance
  }

data Intent = Tap | Scroll | Drag

type Drag =
  { position :: Position
  , anchor :: Position
  , lastFrameAt :: Timestamp
  , lastMovedAt :: Timestamp
  , scrollY :: Distance
  }

elapsedSince :: Timestamp -> Timestamp -> Milliseconds
elapsedSince start now = Milliseconds (now - start)

initialFrameDuration :: Milliseconds
initialFrameDuration = Milliseconds 16.0

tremorDelay :: Milliseconds
tremorDelay = Milliseconds 60.0

isTouch :: PointerType -> Boolean
isTouch = case _ of
  Touch -> true
  Mouse -> false
  Pen -> false

newtype DragThreshold = DragThreshold Distance

dragThreshold :: PointerType -> DragThreshold
dragThreshold input = DragThreshold $ if isTouch input then touchThreshold else mouseAndPenThreshold
  where
  touchThreshold = Pixels 8.0
  mouseAndPenThreshold = Pixels 4.0

intent :: Press -> Position -> Intent
intent press point = classify (dragThreshold press.input) (offsetFrom press.start point)
  where
  vertical { x, y } = abs y > abs x
  classify (DragThreshold limit) movement@(Offset delta)
    | distance movement <= limit = Tap
    | isTouch press.input && press.target == Label && vertical delta = Scroll
    | otherwise = Drag

-- Require both fingers to travel together so pinching and scrolling leave history alone
swipeDirection :: Offset -> Offset -> Maybe History.Direction
swipeDirection (Offset a) (Offset b) = do
  guard (horizontal a && horizontal b && together)
  pure (if a.x < 0.0 then History.Undo else History.Redo)
  where
  horizontal finger = abs finger.x >= 48.0 && abs finger.y * 2.0 <= abs finger.x
  together = abs (a.x - b.x) <= 24.0 && abs (a.y - b.y) <= 24.0

easedDragOffset :: DragThreshold -> Offset -> Offset
easedDragOffset (DragThreshold (Pixels limit)) movement@(Offset delta) = do
  let
    dragEaseDistance = 10.0
    Pixels travel = distance movement
    gain = max 0.0 (1.0 - exp ((limit - travel) / dragEaseDistance))
  Offset { x: delta.x * gain, y: delta.y * gain }

dragOffset :: Press -> Position -> Distance -> Offset
dragOffset press point (Pixels scrollY) = do
  let
    Pixels startScrollY = press.startScrollY
    Offset pull = easedDragOffset (dragThreshold press.input) (offsetFrom press.start point)
  Offset $ pull { y = pull.y + scrollY - startScrollY }

-- Comparing consecutive events would miss a slow drag
withinMovementTolerance :: Position -> Position -> Boolean
withinMovementTolerance anchor point = distance (offsetFrom anchor point) <= movementTolerance
  where
  movementTolerance = Pixels 3.0

startDrag :: Position -> Timestamp -> Distance -> Drag
startDrag position now scrollY = do
  let
    Milliseconds firstFrame = initialFrameDuration
  { position, anchor: position, lastFrameAt: now - firstFrame, lastMovedAt: now, scrollY }

shouldMove :: Press -> Drag -> Position -> Timestamp -> Boolean
shouldMove press drag position now = do
  let
    resting = elapsedSince drag.lastMovedAt now >= tremorDelay
    tremor = isTouch press.input && resting && withinMovementTolerance drag.anchor position
  position /= drag.position && not tremor

trackMovement ::
  Drag ->
  Timestamp ->
  Distance ->
  { movement :: Drag
  , elapsed :: Milliseconds
  , stationaryFor :: Milliseconds
  , paused :: Boolean
  , resuming :: Boolean
  }
trackMovement drag now scrollY = do
  let
    tracking = drag { lastFrameAt = now, scrollY = scrollY }
    -- Reset the anchor only once per pause so slow movements still add up
    previousStillTime = elapsedSince drag.lastMovedAt drag.lastFrameAt
    currentStillTime = elapsedSince drag.lastMovedAt now
    reachedRest = previousStillTime < tremorDelay && currentStillTime >= tremorDelay
    next
      | scrollY /= drag.scrollY || not (withinMovementTolerance drag.anchor drag.position) =
        tracking { anchor = drag.position, lastMovedAt = now }
      | reachedRest = tracking { anchor = drag.position }
      | otherwise = tracking
    pauseAfter = Milliseconds 36.0
    stationaryFor = elapsedSince next.lastMovedAt now
    paused = stationaryFor >= pauseAfter
    resuming = currentStillTime >= pauseAfter && not paused
    elapsed = elapsedSince drag.lastFrameAt now
  { movement: next
  , elapsed: if resuming then min elapsed initialFrameDuration else elapsed
  , stationaryFor
  , paused
  , resuming
  }

-- Starting near the edge alone shouldn't scroll the page
autoScroll ::
  Press -> Drag -> { now :: Timestamp, height :: Distance, previewing :: Boolean } -> Distance
autoScroll press drag { now, height: Pixels height, previewing } =
  -- Give a finger time to release a target as it scrolls into reach
  Pixels $ if previewing then movement * 0.45 else movement
  where
  Position position = drag.position
  elapsed = elapsedSince drag.lastFrameAt now
  maxZoneHeight = 68.0
  zoneFraction = 0.12
  maxSpeed = 0.58
  maxFrameTime = Milliseconds 34.0
  Milliseconds frameTime = clamp (Milliseconds 0.1) maxFrameTime elapsed
  Position start = press.start
  DragThreshold (Pixels limit) = dragThreshold press.input
  travel = position.y - start.y
  sideways = abs (position.x - start.x)
  zone = min maxZoneHeight (height * zoneFraction)
  scrollBy gap = frameTime * maxSpeed * clamp 0.0 1.0 (1.0 - gap / zone)
  movement
    | not (isTouch press.input) || height <= 0.0 || abs travel <= max limit sideways = 0.0
    | travel > 0.0 = scrollBy (height - position.y)
    | otherwise = -scrollBy position.y
