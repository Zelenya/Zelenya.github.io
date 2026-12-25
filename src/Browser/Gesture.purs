module Browser.Gesture
  ( Press
  , GrabTarget(..)
  , Intent(..)
  , Drag
  , elapsedSince
  , intent
  , startDrag
  , shouldMove
  , trackMovement
  , dragOffset
  , autoScroll
  )
  where

import Prelude

import Data.Number (abs, exp)
import Data.Time.Duration (Milliseconds(..))
import Graph.Geometry (Distance(..), Offset(..), Position(..), distance, offsetFrom)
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

touchTremorDelay :: Milliseconds
touchTremorDelay = Milliseconds 60.0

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

easedDragOffset :: DragThreshold -> Offset -> Offset
easedDragOffset (DragThreshold (Pixels limit)) movement@(Offset delta) =
  let
    dragEaseDistance = 10.0
    Pixels travel = distance movement
    gain = max 0.0 (1.0 - exp ((limit - travel) / dragEaseDistance))
  in
    Offset { x: delta.x * gain, y: delta.y * gain }

dragOffset :: Press -> Position -> Distance -> Offset
dragOffset press point (Pixels scrollY) =
  let
    Pixels startScrollY = press.startScrollY
    Offset pull = easedDragOffset (dragThreshold press.input) (offsetFrom press.start point)
  in
    Offset $ pull { y = pull.y + scrollY - startScrollY }

-- Comparing consecutive events would miss a slow drag
withinMovementTolerance :: Position -> Position -> Boolean
withinMovementTolerance anchor point = distance (offsetFrom anchor point) <= movementTolerance
  where
  movementTolerance = Pixels 3.0

startDrag :: Position -> Timestamp -> Distance -> Drag
startDrag position now scrollY =
  let
    Milliseconds firstFrame = initialFrameDuration
  in
    { position, anchor: position, lastFrameAt: now - firstFrame, lastMovedAt: now, scrollY }

shouldMove :: Press -> Drag -> Position -> Timestamp -> Boolean
shouldMove press drag position now =
  let
    tremor = isTouch press.input
      && elapsedSince drag.lastMovedAt now >= touchTremorDelay
      && withinMovementTolerance drag.anchor position
  in
    position /= drag.position && not tremor

trackMovement :: Drag -> Timestamp -> Distance -> Drag
trackMovement drag now scrollY =
  let
    tracking = drag { lastFrameAt = now, scrollY = scrollY }
  in
    if scrollY == drag.scrollY && withinMovementTolerance drag.anchor drag.position
    then tracking
    else tracking { anchor = drag.position, lastMovedAt = now }

-- Starting near the edge alone shouldn't scroll the page
autoScroll ::
  Press -> { height :: Distance, position :: Position, elapsed :: Milliseconds } -> Distance
autoScroll press { height: Pixels height, position: Position position, elapsed } =
  Pixels movement
  where
  maxZoneHeight = 68.0
  zoneFraction = 0.12
  maxSpeed = 0.58
  maxFrameTime = Milliseconds 34.0
  Milliseconds frameTime = clamp (Milliseconds 0.0) maxFrameTime elapsed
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
