module Browser.Gesture
  ( Press
  , GrabTarget(..)
  , Intent(..)
  , Drag
  , Step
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
import Data.Maybe (Maybe(..))
import Data.Number (abs, exp)
import Data.Time.Duration (Milliseconds(..))
import Graph.Geometry
  (Distance(..), Offset(..), Position(..), distance, distanceBetween, offsetFrom, scale)
import Graph.History as History
import Hylograph.Transition.RAF (Timestamp)
import Hylograph.Transition.Tick (lerpClamped)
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

initialFrameDuration :: Number
initialFrameDuration = 16.0

tremorDelay :: Milliseconds
tremorDelay = Milliseconds 60.0

isTouch :: PointerType -> Boolean
isTouch = case _ of
  Touch -> true
  Mouse -> false
  Pen -> false

dragThreshold :: PointerType -> Distance
dragThreshold input = Pixels $ if isTouch input then 8.0 else 4.0

intent :: Press -> Position -> Intent
intent press point = classify (offsetFrom press.start point)
  where
  classify movement@(Offset { x, y })
    | distance movement <= dragThreshold press.input = Tap
    | isTouch press.input && press.target == Label && abs y > abs x = Scroll
    | otherwise = Drag

-- Require both fingers to travel together so pinching and scrolling leave history alone
swipeDirection :: Offset -> Offset -> Maybe History.Direction
swipeDirection (Offset a) (Offset b) = do
  guard (horizontal a && horizontal b && together)
  pure (if a.x < 0.0 then History.Undo else History.Redo)
  where
  horizontal finger = abs finger.x >= 48.0 && abs finger.y * 2.0 <= abs finger.x
  together = abs (a.x - b.x) <= 24.0 && abs (a.y - b.y) <= 24.0

dragOffset :: Press -> Position -> Distance -> Offset
dragOffset press point (Pixels scrollY) = do
  let
    Pixels startScrollY = press.startScrollY
    Pixels limit = dragThreshold press.input
    movement = offsetFrom press.start point
    Pixels travel = distance movement
    dragEaseDistance = 10.0
    gain = max 0.0 (1.0 - exp ((limit - travel) / dragEaseDistance))
    Offset pull = scale gain movement
  Offset $ pull { y = pull.y + scrollY - startScrollY }

-- Comparing consecutive events would miss a slow drag
withinMovementTolerance :: Position -> Position -> Boolean
withinMovementTolerance anchor point = distanceBetween anchor point <= Pixels 3.0

startDrag :: Position -> Timestamp -> Distance -> Drag
startDrag position now scrollY =
  { position, anchor: position, lastFrameAt: now - initialFrameDuration, lastMovedAt: now, scrollY }

shouldMove :: Press -> Drag -> Position -> Timestamp -> Boolean
shouldMove press drag position now = do
  let
    resting = elapsedSince drag.lastMovedAt now >= tremorDelay
    -- A queued move may have crossed a target and returned before the next frame.
    nearby = withinMovementTolerance drag.anchor
    tremor = isTouch press.input && resting && nearby drag.position && nearby position
  position /= drag.position && not tremor

type Step = { movement :: Drag, elapsed :: Maybe Milliseconds, tracking :: Boolean }

trackMovement :: Press -> Drag -> Timestamp -> Distance -> Step
trackMovement press drag now scrollY = do
  let
    frame = drag { lastFrameAt = now, scrollY = scrollY }
    -- Reset the anchor only once per pause so slow movements still add up
    previousStillTime = elapsedSince drag.lastMovedAt drag.lastFrameAt
    currentStillTime = elapsedSince drag.lastMovedAt now
    reachedRest = previousStillTime < tremorDelay && currentStillTime >= tremorDelay
    -- Applying the touch tolerance to a slow mouse drag repeatedly stops the springs.
    moved
      | isTouch press.input = not (withinMovementTolerance drag.anchor drag.position)
      | otherwise = drag.position /= drag.anchor
    next
      | scrollY /= drag.scrollY || moved = frame { anchor = drag.position, lastMovedAt = now }
      | reachedRest = frame { anchor = drag.position }
      | otherwise = frame
    pauseAfter = Milliseconds 36.0
    stationaryFor = elapsedSince next.lastMovedAt now
    elapsed
      | stationaryFor >= pauseAfter = Nothing
      | currentStillTime >= pauseAfter || drag.lastFrameAt < drag.lastMovedAt =
        Just (Milliseconds initialFrameDuration)
      | otherwise = Just (elapsedSince drag.lastFrameAt now)
  { movement: next, elapsed, tracking: stationaryFor < tremorDelay }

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
  Pixels limit = dragThreshold press.input
  travel = position.y - start.y
  sideways = abs (position.x - start.x)
  zone = min maxZoneHeight (height * zoneFraction)
  scrollBy gap = lerpClamped 0.0 (frameTime * maxSpeed) (1.0 - gap / zone)
  movement
    | not (isTouch press.input) || height <= 0.0 || abs travel <= max limit sideways = 0.0
    | travel > 0.0 = scrollBy (height - position.y)
    | otherwise = -scrollBy position.y
