module Browser.Gesture
  ( Press
  , Input(..)
  , Intent(..)
  , Drag
  , Step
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
import Web.PointerEvent.PointerEvent (PointerId)

data Input = MouseOrPen | TouchLabel | TouchMarker
  derive (Eq)

type Press = { id :: PointerId, input :: Input, start :: Position, scrollY :: Distance }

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

dragThreshold :: Press -> Distance
dragThreshold press = Pixels $ if press.input == MouseOrPen then 4.0 else 8.0

intent :: Press -> Position -> Intent
intent press point = case offsetFrom press.start point of
  movement@(Offset { x, y })
    | distance movement <= dragThreshold press -> Tap
    | press.input == TouchLabel && abs y > abs x -> Scroll
    | otherwise -> Drag

-- Require both fingers to travel together so pinching and scrolling leave history alone
swipeDirection :: Offset -> Offset -> Maybe History.Direction
swipeDirection (Offset a) (Offset b) = do
  guard (horizontal a && horizontal b && together)
  pure (if a.x < 0.0 then History.Undo else History.Redo)
  where
  horizontal finger = abs finger.x >= 48.0 && abs finger.y * 2.0 <= abs finger.x
  together = abs (a.x - b.x) <= 24.0 && abs (a.y - b.y) <= 24.0

dragOffset :: Press -> Position -> Distance -> Offset
dragOffset press@{ scrollY: Pixels initial } point (Pixels scrollY) =
  Offset $ pull { y = pull.y + scrollY - initial }
  where
  Pixels limit = dragThreshold press
  movement = offsetFrom press.start point
  Pixels travel = distance movement
  Offset pull = scale (max 0.0 (1.0 - exp ((limit - travel) / 10.0))) movement

-- Comparing consecutive events would miss a slow drag
withinMovementTolerance :: Position -> Position -> Boolean
withinMovementTolerance anchor point = distanceBetween anchor point <= Pixels 3.0

startDrag :: Position -> Timestamp -> Distance -> Drag
startDrag position now scrollY =
  { position, anchor: position, lastFrameAt: now - frame, lastMovedAt: now, scrollY }
  where
  Milliseconds frame = initialFrameDuration

shouldMove :: Press -> Drag -> Position -> Timestamp -> Boolean
shouldMove press drag position now = position /= drag.position && not tremor
  where
  -- A queued move may have crossed a target and returned before the next frame.
  nearby = withinMovementTolerance drag.anchor
  resting = elapsedSince drag.lastMovedAt now >= tremorDelay
  tremor = press.input /= MouseOrPen && resting && nearby drag.position && nearby position

type Step = { movement :: Drag, elapsed :: Maybe Milliseconds, tracking :: Boolean }

trackMovement :: Press -> Drag -> Timestamp -> Distance -> Step
trackMovement press drag now scrollY = { movement, elapsed, tracking: still < tremorDelay }
  where
  frame = drag { lastFrameAt = now, scrollY = scrollY }
  paused = elapsedSince drag.lastMovedAt now
  -- Reset the anchor only once per pause so slow movements still add up
  moved
    | press.input /= MouseOrPen = not (withinMovementTolerance drag.anchor drag.position)
    | otherwise = drag.position /= drag.anchor
  movement
    | scrollY /= drag.scrollY || moved = frame { anchor = drag.position, lastMovedAt = now }
    | paused >= tremorDelay && elapsedSince drag.lastMovedAt drag.lastFrameAt < tremorDelay =
      frame { anchor = drag.position }
    | otherwise = frame
  still = elapsedSince movement.lastMovedAt now
  pauseAfter = Milliseconds 36.0
  elapsed
    | still >= pauseAfter = Nothing
    | paused >= pauseAfter || drag.lastFrameAt < drag.lastMovedAt = Just initialFrameDuration
    | otherwise = Just (elapsedSince drag.lastFrameAt now)

-- Starting near the edge alone shouldn't scroll the page
autoScroll ::
  Press -> Drag -> { now :: Timestamp, height :: Distance, previewing :: Boolean } -> Distance
autoScroll press drag { now, height: Pixels height, previewing } =
  -- Give a finger time to release a target as it scrolls into reach
  Pixels $ if previewing then movement * 0.45 else movement
  where
  Offset { x, y: travel } = offsetFrom press.start drag.position
  Position position = drag.position
  frameTime = clamp 0.1 34.0 (now - drag.lastFrameAt)
  Pixels limit = dragThreshold press
  zone = min 68.0 (height * 0.12)
  scrollBy gap = lerpClamped 0.0 (frameTime * 0.58) (1.0 - gap / zone)
  movement
    | press.input == MouseOrPen || height <= 0.0 || abs travel <= max limit (abs x) = 0.0
    | travel > 0.0 = scrollBy (height - position.y)
    | otherwise = -scrollBy position.y
