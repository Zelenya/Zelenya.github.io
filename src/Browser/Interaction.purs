module Browser.Interaction (start) where

import Prelude

import Browser.Gesture (GrabTarget(..), Intent(..), Press, elapsedSince)
import Browser.Gesture as Gesture
import Browser.View as View
import Data.Array as Array
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn2)
import Graph.Geometry (Distance(..), Position(..))
import Graph.Layout (Viewport(..))
import Graph.Model (Node(Care), describe, nodes)
import Hylograph.Transition.RAF as RAF
import Physics.Simulation as Sim
import Web.DOM.Element (Element)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
import Web.Event.Event (EventType(..))
import Web.Event.Event as Event
import Web.Event.EventTarget as Target
import Web.HTML (window)
import Web.HTML.Event.DragEvent.EventTypes (dragstart)
import Web.HTML.Event.EventTypes (blur, click)
import Web.HTML.HTMLDocument as Document
import Web.HTML.Window as Window
import Web.PointerEvent.Element (setPointerCapture)
import Web.PointerEvent.EventTypes as PointerEvents
import Web.PointerEvent.PointerEvent as Pointer
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Web.UIEvent.MouseEvent as Mouse

type BrowserSnapshot = { now :: RAF.Timestamp, height :: Distance, scrollY :: Distance }

type Handlers =
  { down :: Node -> Press -> Effect Boolean
  , move :: Pointer.PointerId -> Position -> BrowserSnapshot -> Effect Unit
  , finish :: InteractionEnd -> Maybe Pointer.PointerId -> RAF.Timestamp -> Effect Unit
  , scrolled :: BrowserSnapshot -> Effect Unit
  , dispose :: Effect Unit
  }

foreign import observeLayout ::
  EffectFn2 Element (EffectFn1 { mobile :: Boolean, reduced :: Boolean } Unit) Unit
foreign import samePointer :: Pointer.PointerId -> Pointer.PointerId -> Boolean
foreign import isPointerClick :: Event.Event -> Boolean

data InteractionEnd = Released | Cancelled

data PressOrigin = FromIdle | DuringReturn RAF.Timestamp

type Return =
  { startedAt :: RAF.Timestamp
  , lastFrameAt :: RAF.Timestamp
  , duration :: Milliseconds
  }

data Phase
  = Idle
  | Pressed Node Press PressOrigin
  | Dragging Press Gesture.Drag
  | Returning Return

followDuration :: Milliseconds
followDuration = Milliseconds 540.0

readBrowserSnapshot :: Window.Window -> Effect BrowserSnapshot
readBrowserSnapshot win = ado
  now <- RAF.performanceNow
  height <- Window.innerHeight win
  scrollY <- Pixels <$> Window.scrollY win
  in { now, height: Pixels $ Int.toNumber height, scrollY }

start :: Effect Unit
start = do
  win <- window
  doc <- Window.document win
  canvas <- querySelector (QuerySelector "main") (Document.toParentNode doc)
  for_ canvas (installListeners win)

installListeners :: Window.Window -> Element -> Effect Unit
installListeners win canvas = do
  activeHandlers <- Ref.new Nothing
  -- A resize can replace the controller before the click arrives
  blockClick <- Ref.new false
  let
    page = Window.toEventTarget win
    graph = Element.toEventTarget canvas
    withActive action = Ref.read activeHandlers >>= flip for_ action
    refresh { mobile, reduced } = do
      withActive _.dispose
      let
        viewport = if mobile then Mobile else Desktop
      view <- View.createView canvas { viewport, reduced }
      handlers <- traverse (createHandlers win blockClick) view
      Ref.write handlers activeHandlers
      View.setClass canvas "interactive" (isJust handlers)
    on target kind handle = do
      listener <- Target.eventListener handle
      Target.addEventListener kind listener false target
    onPointer target kind handle = on target kind \event -> for_ (Pointer.fromEvent event) \e ->
      withActive \handlers -> do
        snapshot <- readBrowserSnapshot win
        let
          mouse = Pointer.toMouseEvent e
          position = Position
            { x: Int.toNumber (Mouse.clientX mouse), y: Int.toNumber (Mouse.clientY mouse) }
        handle handlers e position snapshot
    cancelInteraction id = withActive \handlers ->
      RAF.performanceNow >>= handlers.finish Cancelled id

  runEffectFn2 observeLayout canvas (mkEffectFn1 refresh)
  onPointer graph PointerEvents.pointerdown \handlers e position snapshot ->
    when (Pointer.isPrimary e && Mouse.button (Pointer.toMouseEvent e) == 0) do
      for_ (Event.target (Pointer.toEvent e) >>= Element.fromEventTarget) \target -> do
        key <- Element.closest (QuerySelector "li") target >>= traverse Element.id
        let
          nodeFor name = Array.find (\n -> (describe n).key == name) nodes
        for_ (key >>= nodeFor) \node -> do
          marker <- Element.closest (QuerySelector ".mark") target
          let
            press =
              { pointerId: Pointer.pointerId e
              , input: Pointer.pointerType e
              , target: if isJust marker then Marker else Label
              , start: position
              , startScrollY: snapshot.scrollY
              }
          accepted <- handlers.down node press
          when accepted $ setPointerCapture press.pointerId target
  onPointer page PointerEvents.pointermove \handlers e position snapshot ->
    handlers.move (Pointer.pointerId e) position snapshot
  onPointer page PointerEvents.pointerup \handlers e position snapshot -> do
    let
      id = Pointer.pointerId e
    handlers.move id position snapshot
    handlers.finish Released (Just id) snapshot.now
  for_ [ PointerEvents.pointercancel, PointerEvents.lostpointercapture ] \kind ->
    on page kind \event -> for_ (Pointer.fromEvent event) \e ->
      cancelInteraction $ Just $ Pointer.pointerId e
  on page blur \_ -> cancelInteraction Nothing
  on page keydown \event -> for_ (Keyboard.fromEvent event) \e ->
    when (Keyboard.key e == "Escape") (cancelInteraction Nothing)
  scroll <- Target.eventListener \_ -> withActive \handlers ->
    readBrowserSnapshot win >>= handlers.scrolled
  Target.addEventListenerWithOptions (EventType "scroll") scroll
    { capture: false, once: false, passive: true } page
  on graph dragstart Event.preventDefault
  suppress <- Target.eventListener \event -> when (isPointerClick event) do
    blocked <- Ref.modify' (\previous -> { state: false, value: previous }) blockClick
    when blocked do
      Event.preventDefault event
      Event.stopImmediatePropagation event
  Target.addEventListener click suppress true graph

createHandlers :: Window.Window -> Ref.Ref Boolean -> View.View -> Effect Handlers
createHandlers win blockClick view = do
  let
    environment = view.environment
    home = Sim.prepare environment view.nodeBounds
    idle = { phase: Idle, world: home }
  state <- Ref.new idle
  pendingFrame <- Ref.new Nothing
  let
    cancelFrame = do
      Ref.read pendingFrame >>= flip for_ RAF.cancelAnimationFrame
      Ref.write Nothing pendingFrame
    requestFrame = do
      scheduled <- Ref.read pendingFrame
      unless (isJust scheduled) do
        id <- RAF.requestAnimationFrame \_ -> do
          Ref.write Nothing pendingFrame
          readBrowserSnapshot win >>= tick
        Ref.write (Just id) pendingFrame
    reset = do
      cancelFrame
      Ref.write idle state
      view.restore
    render phase world = do
      Ref.write { phase, world } state
      view.render (Sim.placements world)
    tick snapshot = do
      { phase, world } <- Ref.read state
      case phase of
        Idle -> pure unit
        Pressed _ _ FromIdle -> pure unit
        Pressed node press (DuringReturn lastFrameAt) -> do
          next <- Sim.hold world (elapsedSince lastFrameAt snapshot.now)
          render (Pressed node press (DuringReturn snapshot.now)) next
          when (Sim.needsHoldFrame next) requestFrame
        Dragging press drag -> tickDragging snapshot world press drag
        Returning back -> tickReturning snapshot.now world back

    tickDragging snapshot world press drag = do
      let
        elapsed = elapsedSince drag.lastFrameAt snapshot.now
        Pixels scrollBy =
          Gesture.autoScroll press { elapsed, height: snapshot.height, position: drag.position }
      scrollY <-
        if environment.viewport == Mobile && not environment.reduced && scrollBy /= 0.0
        then Window.scrollBy 0 (Int.round scrollBy) win *> (Pixels <$> Window.scrollY win)
        else pure snapshot.scrollY
      let
        pointer = Gesture.dragOffset press drag.position scrollY
        nextDrag = Gesture.trackMovement drag snapshot.now scrollY
        stationaryFor = elapsedSince nextDrag.lastMovedAt snapshot.now
      next <- Sim.drag world { elapsed, pointer }
      render (Dragging press nextDrag) next
      unless environment.reduced $
        when (stationaryFor < followDuration || Sim.hasDriftingNodes next) requestFrame

    tickReturning now world back = do
      let
        age = elapsedSince back.startedAt now
      if age >= back.duration
      then reset
      else do
        next <- Sim.settle world
          { age, elapsed: elapsedSince back.lastFrameAt now, duration: back.duration }
        render (Returning $ back { lastFrameAt = now }) next
        requestFrame

    scrolled snapshot = do
      { phase } <- Ref.read state
      case phase of
        Dragging _ drag -> when (snapshot.scrollY /= drag.scrollY) (tick snapshot)
        Pressed _ _ _ -> pure unit
        Returning _ -> pure unit
        Idle -> pure unit
    down node press = do
      { phase, world } <- Ref.read state
      let
        begin origin = do
          Ref.write false blockClick
          if node == Care
          then pure false
          else do
            let
              grabbed = Sim.grab node world
            unless (Sim.needsHoldFrame grabbed) cancelFrame
            Ref.write { phase: Pressed node press origin, world: grabbed } state
            pure true
      case phase of
        Idle -> begin FromIdle
        Returning back -> begin (DuringReturn back.lastFrameAt)
        Pressed _ _ _ -> pure false
        Dragging _ _ -> pure false
    finish reason id now = do
      { phase, world } <- Ref.read state
      let
        release = do
          view.release
          if environment.reduced
          then reset
          else do
            let
              back = Returning
                { startedAt: now, lastFrameAt: now, duration: Sim.settlingDuration world }
            Ref.write { phase: back, world: Sim.release world } state
            requestFrame
        matches press = maybe true (samePointer press.pointerId) id
      case phase of
        Pressed _ press origin -> when (matches press) do
          case reason of
            Cancelled -> Ref.write true blockClick
            Released -> pure unit
          case origin of
            FromIdle -> Ref.write idle state
            DuringReturn _ -> release
        Dragging press _ -> when (matches press) release
        Idle -> pure unit
        Returning _ -> pure unit
    move id position snapshot = do
      { phase, world } <- Ref.read state
      let
        advance press drag = do
          Ref.write { phase: Dragging press drag, world } state
          tick snapshot
      case phase of
        Pressed node press _ ->
          when (samePointer press.pointerId id) case Gesture.intent press position of
            Tap -> pure unit
            Scroll -> finish Cancelled (Just id) snapshot.now
            Drag -> do
              Ref.write true blockClick
              view.hold node
              advance press (Gesture.startDrag position snapshot.now snapshot.scrollY)
        Dragging press drag ->
          when
            (samePointer press.pointerId id && Gesture.shouldMove press drag position snapshot.now)
            $ advance press (drag { position = position })
        Returning _ -> pure unit
        Idle -> pure unit
    dispose = do
      { phase } <- Ref.read state
      cancelFrame
      case phase of
        Idle -> pure unit
        Pressed _ _ origin -> do
          Ref.write true blockClick
          case origin of
            FromIdle -> pure unit
            DuringReturn _ -> view.restore
        Dragging _ _ -> view.restore
        Returning _ -> view.restore
  pure { down, move, finish, scrolled, dispose }
