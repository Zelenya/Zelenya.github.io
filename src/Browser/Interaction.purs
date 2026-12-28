module Browser.Interaction (start) where

import Prelude

import Browser.Gesture (Input(..), Intent(..), Press)
import Browser.Gesture as Gesture
import Browser.Page (Page, bindPage, setClass)
import Browser.Page as Page
import Browser.View as View
import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_, intercalate)
import Data.Function.Uncurried (Fn2, runFn2)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, mkEffectFn2, runEffectFn2)
import Exploration.Playback as Playback
import Graph.Connections
  (Direction(..), availableParents, cycleParent, original, parentOf, reconnect)
import Graph.Geometry (Distance(..), Offset, Position(..), distance)
import Graph.History as History
import Graph.Layout (Viewport(..))
import Graph.Model (Node(Art, Care, Jay, JustDraw, Play), describe, nodeForKey)
import Graph.Navigation (Arrow(..), FocusMove(..))
import Graph.Placement (moveBranch, shuffle)
import Hylograph.Transition.RAF as RAF
import Physics.Magnet as Magnet
import Physics.Simulation as Sim
import Physics.Spacing (Located)
import Random.LCG (randomSeed)
import Web.DOM.Element as Element
import Web.DOM.ParentNode (QuerySelector(..), querySelector)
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
import Web.UIEvent.FocusEvent.EventTypes (focusin, focusout)
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Web.UIEvent.MouseEvent as Mouse

type BrowserSnapshot = { now :: RAF.Timestamp, height :: Distance, scrollY :: Distance }

type Update = { drawing :: View.Drawing, world :: Sim.World, departure :: Maybe Position }

type ControllerConfig =
  { window :: Window.Window
  , document :: Document.HTMLDocument
  , suppressClick :: Ref.Ref Boolean
  , history :: Ref.Ref (History.History View.Drawing)
  , redraw :: Update -> Effect Unit
  , previous :: Maybe Update
  }

type PointerHandlers =
  { down :: Node -> Press -> Effect Boolean
  , move :: Pointer.PointerEvent -> Position -> BrowserSnapshot -> Effect Unit
  , finish :: InteractionEnd -> Maybe Pointer.PointerId -> RAF.Timestamp -> Effect Unit
  , scrolled :: BrowserSnapshot -> Effect Unit
  , leave :: Effect Unit
  }

type Handlers =
  { view :: View.View
  , pointer :: PointerHandlers
  , whenIdle :: (View.View -> Effect Unit) -> Effect Unit
  , cycle :: Node -> Direction -> Effect Boolean
  , activate :: Node -> Effect Unit
  , tap :: Node -> Effect Unit
  , dismiss :: Effect Unit
  , travel :: History.Direction -> Effect Boolean
  , dispose :: Effect Unit
  }

type Settings = { mobile :: Boolean, reduced :: Boolean }

foreign import observeImpl :: EffectFn2 Element.Element (EffectFn1 Settings Unit) Unit
foreign import observeSwipeImpl :: EffectFn2 Element.Element (EffectFn2 Offset Offset Unit) Unit
foreign import supportsHoverImpl :: Effect Boolean
foreign import isPointerClickImpl :: Event.Event -> Boolean
foreign import samePointerImpl :: Fn2 Pointer.PointerId Pointer.PointerId Boolean

data InteractionEnd = Released | Cancelled
  derive (Eq)

data PressOrigin = FromIdle | DuringSettling

type ActiveDrag =
  { branch :: Magnet.Branch
  , press :: Press
  , movement :: Gesture.Drag
  , drawn :: Position
  , preview :: Maybe Magnet.Preview
  }

data Phase = Free | Pressed Node Press PressOrigin | Dragging ActiveDrag

type DragFrame =
  { pose :: Sim.World
  , target :: Maybe Magnet.Preview
  , items :: Array Located
  , step :: Gesture.Step
  }

readSnapshot :: Window.Window -> Effect BrowserSnapshot
readSnapshot win = ado
  now <- RAF.performanceNow
  height <- Window.innerHeight win
  scrollY <- Pixels <$> Window.scrollY win
  in { now, height: Pixels $ Int.toNumber height, scrollY }

isTouch :: Pointer.PointerEvent -> Boolean
isTouch event = case Pointer.pointerType event of
  Pointer.Touch -> true
  Pointer.Mouse -> false
  Pointer.Pen -> false

start :: Effect Unit
start = do
  win <- window
  doc <- Window.document win
  canvas <- querySelector (QuerySelector "main") (Document.toParentNode doc)
  for_ canvas \element -> bindPage element >>= flip for_ (installListeners win doc)

installListeners :: Window.Window -> Document.HTMLDocument -> Page -> Effect Unit
installListeners win doc bindings = do
  seed <- randomSeed
  activeHandlers <- Ref.new Nothing
  history <- Ref.new History.empty
  -- A resize can replace the controller before the click arrives
  suppressClick <- Ref.new false
  listen seed activeHandlers history suppressClick
  where
  { canvas } = Page.bindings bindings
  touchTarget target = do
    marker <- Element.closest (QuerySelector ".mark") target
    pure (if isJust marker then TouchMarker else TouchLabel)
  page = Window.toEventTarget win
  graph = Element.toEventTarget canvas
  on target kind handle = do
    listener <- Target.eventListener handle
    Target.addEventListener kind listener false target
  targetElement = Event.target >=> Element.fromEventTarget
  nodeForElement target = do
    key <- Element.closest (QuerySelector "main li") target >>= traverse Element.id
    pure (key >>= nodeForKey)
  withEventNode event action = for_ (targetElement event) \target ->
    nodeForElement target >>= flip for_ (action target)
  highlightHoveredNode view target =
    nodeForElement target >>= maybe view.restoreFeedback (view.feedback.highlightPath <<< Just)

  listen seed activeHandlers history suppressClick = do
    runEffectFn2 observeImpl canvas $ mkEffectFn1 \settings -> rebuild settings Nothing
    runEffectFn2 observeSwipeImpl canvas $ mkEffectFn2 \first second -> withActive \handlers ->
      when (handlers.view.environment.viewport == Mobile) do
        for_ (Gesture.swipeDirection first second) (void <<< handlers.travel)
    onPointer graph PointerEvents.pointerdown \handlers e position snapshot -> do
      let
        touch = isTouch e
        extraTouch = touch && not (Pointer.isPrimary e)
      when (extraTouch && handlers.view.environment.viewport == Mobile) do
        handlers.pointer.finish Cancelled Nothing snapshot.now
        Ref.write true suppressClick
      when (Pointer.isPrimary e && Mouse.button (Pointer.toMouseEvent e) == 0) do
        withEventNode (Pointer.toEvent e) \target node -> do
          input <- if touch then touchTarget target else pure MouseOrPen
          let
            id = Pointer.pointerId e
          accepted <-
            handlers.pointer.down node { id, input, start: position, scrollY: snapshot.scrollY }
          when accepted $ setPointerCapture id target
    onPointer page PointerEvents.pointermove _.pointer.move
    on graph PointerEvents.pointerover \event -> for_ (Pointer.fromEvent event) \e -> do
      supportsHover <- supportsHoverImpl
      let
        hoverEnabled = supportsHover && not (isTouch e)
      setClass canvas "hover-enabled" hoverEnabled
      when hoverEnabled $ withIdleView \view ->
        for_ (targetElement event) (highlightHoveredNode view)
    on graph PointerEvents.pointerleave \_ -> do
      withActive _.pointer.leave
      setClass canvas "hover-enabled" false
      withIdleView _.restoreFeedback
    on graph focusin \_ -> do
      withIdleView _.restoreFeedback
      withActive _.view.revealFocus
    on graph focusout \_ -> withIdleView _.restoreFeedback
    on (Document.toEventTarget doc) (Event.EventType "visibilitychange") \_ -> do
      cancelInteraction Nothing
      withIdleView _.restoreFeedback
    onPointer page PointerEvents.pointerup \handlers e position snapshot -> do
      handlers.pointer.move e position snapshot
      handlers.pointer.finish Released (Just (Pointer.pointerId e)) snapshot.now
    for_ [ PointerEvents.pointercancel, PointerEvents.lostpointercapture ] \kind ->
      on page kind \event -> for_ (Pointer.fromEvent event) \e ->
        cancelInteraction $ Just $ Pointer.pointerId e
    on page blur \_ -> cancelInteraction Nothing
    on page keydown \event -> for_ (Keyboard.fromEvent event) \e -> withActive \h -> do
      let
        key = Keyboard.key e
        shift = Keyboard.shiftKey e
        ctrl = Keyboard.ctrlKey e
        meta = Keyboard.metaKey e
        prevent = Event.preventDefault event
        consume action = action >>= flip when prevent
      when (key == "Escape") $ cancelInteraction Nothing *> h.dismiss
      unless (Keyboard.altKey e || Keyboard.isComposing e) do
        when (ctrl /= meta && (key == "z" || key == "Z")) $ for_ (targetElement event) \target -> do
          editor <- Element.closest
            (QuerySelector "input, textarea, select, [contenteditable], [role=textbox]") target
          unless (isJust editor) $ consume (h.travel (if shift then History.Redo else History.Undo))
        unless (ctrl || meta) $ withEventNode event \_ node -> do
          let
            move direction = prevent *> h.view.moveFocus node direction
          case key, shift of
            "ArrowLeft", false -> move (Towards Left)
            "ArrowRight", false -> move (Towards Right)
            "ArrowUp", false -> move (Towards Up)
            "ArrowDown", false -> move (Towards Down)
            "Home", false -> move Home
            "ArrowLeft", true -> consume (h.cycle node Previous)
            "ArrowRight", true -> consume (h.cycle node Next)
            _, false
              | (node == Art || node == Play) && (key == " " || key == "Enter") ->
                prevent *> unless (Keyboard.repeat e) (h.activate node)
            _, _ -> pure unit
    on graph click \event -> for_ (targetElement event) \target ->
      nodeForElement target >>= case _ of
        Nothing -> withActive _.dismiss
        Just node -> do
          withActive \handlers -> handlers.activate node
          -- A touch pointer leaves before click, and dragged clicks are suppressed in capture
          when (isPointerClickImpl event && Array.notElem node [ Care, Art, Play, Jay ]) do
            hovering <- Element.matches (QuerySelector ".hover-enabled") canvas
            -- Let the focus scroll settle before starting the one-shot highlight
            unless hovering $ void $ RAF.requestAnimationFrame \_ -> withActive \handlers ->
              handlers.tap node
    on page (Event.EventType "scroll") \_ -> withActive \handlers ->
      readSnapshot win >>= handlers.pointer.scrolled
    on graph dragstart Event.preventDefault
    suppress <- Target.eventListener \event -> when (isPointerClickImpl event) do
      blocked <- Ref.modify' (\previous -> { state: false, value: previous }) suppressClick
      when blocked do
        Event.preventDefault event
        Event.stopImmediatePropagation event
    Target.addEventListener click suppress true graph
    where
    withActive action = Ref.read activeHandlers >>= flip for_ action
    withIdleView action = withActive \handlers -> handlers.whenIdle action
    cancelInteraction id = withActive \handlers ->
      RAF.performanceNow >>= handlers.pointer.finish Cancelled id

    rebuild :: Settings -> Maybe Update -> Effect Unit
    rebuild settings@{ mobile, reduced } update = do
      prior <- Ref.read activeHandlers
      for_ prior _.dispose
      let
        requested = (_.drawing <$> update) <|> (_.view.drawing <$> prior)
        previousGraph = maybe original _.view.drawing.connections prior
      measured <- View.createView win bindings { viewport, reduced, seed, previousGraph } requested
      let
        config = { window: win, document: doc, history, suppressClick, redraw, previous: update }
      handlers <- traverse (createHandlers config) measured
      Ref.write handlers activeHandlers
      setClass canvas "interactive" (isJust handlers)
      for_ handlers _.view.revealFocus
      where
      viewport = if mobile then Mobile else Desktop
      redraw = rebuild settings <<< Just

    onPointer target kind handle = on target kind \event -> for_ (Pointer.fromEvent event) \e ->
      withActive \handlers -> do
        snapshot <- readSnapshot win
        let
          mouse = Pointer.toMouseEvent e
          position = Position
            { x: Int.toNumber (Mouse.clientX mouse), y: Int.toNumber (Mouse.clientY mouse) }
        handle handlers e position snapshot

createHandlers :: ControllerConfig -> View.View -> Effect Handlers
createHandlers { window: win, document: doc, history, suppressClick, redraw, previous } view = do
  exploration <- Playback.create win (Document.toDocument doc) view
  previousPointer <- Ref.new Nothing
  state <- Ref.new idle
  pendingFrame <- Ref.new Nothing
  initialize exploration previousPointer state pendingFrame
  where
  layout@{ connections, originalBounds } = view.drawing
  { canvas, announce } = Page.bindings view.page
  environment = view.environment
  home = Sim.prepare environment layout.bounds
  idle = { phase: Free, world: home }

  initialize exploration previousPointer state pendingFrame = do
    case previous of
      Just { world: source, departure }
        | not environment.reduced -> do
          now <- RAF.performanceNow
          let
            world = Sim.retarget source home (JustDraw <$ departure)
          view.beginReturn
          render Free (Sim.startSettling (Milliseconds now) world)
          requestFrame
      _ -> reset
    for_ (previous >>= _.departure) exploration.fly
    pure { view, pointer, whenIdle, cycle, activate, tap, dismiss, travel, dispose }
    where
    pointer = { down, move, finish, scrolled, leave: clearPreviousPointer }
    dismiss = exploration.cancel
    tap node = whenFree unit \_ -> view.feedback.tap node
    cancelFrame = do
      Ref.read pendingFrame >>= flip for_ RAF.cancelAnimationFrame
      Ref.write Nothing pendingFrame
    requestFrame = do
      scheduled <- Ref.read pendingFrame
      unless (isJust scheduled) do
        id <- RAF.requestAnimationFrame \_ -> do
          Ref.write Nothing pendingFrame
          readSnapshot win >>= tick
        Ref.write (Just id) pendingFrame
    clearPreviousPointer = Ref.write Nothing previousPointer
    reset = do
      clearPreviousPointer
      cancelFrame
      Ref.write idle state
      view.rest
      view.restoreFeedback
    save phase world = Ref.write { phase, world } state
    render phase world = do
      save phase world
      view.render Nothing (map _.pose (Sim.placements world))

    hover world event point { now, scrollY } =
      when (moves && hovering && mouseLike && not environment.reduced) do
        lastPoint <- Ref.modify' (\old -> { state: Just local, value: old }) previousPointer
        for_ lastPoint \from -> do
          let
            next = Sim.hover world (Milliseconds now) from local
          save Free next
          when (Sim.animating next) requestFrame
      where
      local = view.localPoint point scrollY
      moves = Event.type_ (Pointer.toEvent event) == PointerEvents.pointermove
      hovering = Pointer.isPrimary event && Mouse.buttons (Pointer.toMouseEvent event) == 0
      mouseLike = not (isTouch event)

    tick :: BrowserSnapshot -> Effect Unit
    tick snapshot = do
      { phase, world } <- Ref.read state
      case phase of
        Free -> animate phase world (Sim.tick now world)
        Pressed _ _ FromIdle -> animate phase world (Sim.tick now world)
        Pressed _ _ DuringSettling -> do
          let
            next = Sim.tick now world
          render phase next
          when (Sim.returning next) requestFrame
        Dragging active@{ press, movement, preview, branch } -> do
          let
            Pixels scrollBy = Gesture.autoScroll press movement
              { now: snapshot.now, height: snapshot.height, previewing: isJust preview }
            scrolling = environment.viewport == Mobile && scrollBy /= 0.0
          scrollY <-
            if scrolling
            then Window.scrollBy 0 (Int.round scrollBy) win *> (Pixels <$> Window.scrollY win)
            else pure snapshot.scrollY
          { pose, target, items, step } <- updateDrag snapshot.now scrollY world active
          let
            connection = target <#> \choice -> { child: branch.node, parent: choice.node }
            tracked =
              active { movement = step.movement, drawn = movement.position, preview = target }
          save (Dragging tracked) pose
          view.render connection (map (maybe _.pose Magnet.highlight target) items)
          when (step.tracking || Sim.animating pose) requestFrame
      where
      now = Milliseconds snapshot.now
      animate phase world next
        -- Tab may have moved focus to a different branch during the return.
        | Sim.returning world && not (Sim.returning next) = reset *> view.revealFocus
        | Sim.animating next = render phase next *> requestFrame
        | otherwise = save phase next *> view.rest

    updateDrag :: RAF.Timestamp -> Distance -> Sim.World -> ActiveDrag -> Effect DragFrame
    updateDrag now scrollY world { branch, press, movement, preview } = do
      next <- Sim.drag world
        { now: time, pointer: offset, elapsed: step.elapsed, target: map _.node preview }
      let
        pose = if Sim.returning next then Sim.tick time next else next
        items = Sim.placements pose
      pure { pose, target: targetFor items, items, step }
      where
      offset = Gesture.dragOffset press movement.position scrollY
      step = Gesture.trackMovement press movement now scrollY
      time = Milliseconds now
      local = view.localPoint movement.position scrollY
      targetFor = Magnet.selectTarget layout.canvas branch preview local (distance offset)

    scrolled snapshot = do
      clearPreviousPointer
      { phase } <- Ref.read state
      case phase of
        Dragging active -> when (snapshot.scrollY /= active.movement.scrollY) requestFrame
        Pressed _ _ _ -> pure unit
        Free -> whenIdle _.restoreFeedback
    whenIdle action = whenFree unit \world -> unless (Sim.returning world) (action view)
    -- A branch can be picked up again mid-return, but only one pointer owns it at a time.
    whenFree :: forall a. a -> (Sim.World -> Effect a) -> Effect a
    whenFree blocked action = do
      { phase, world } <- Ref.read state
      case phase of
        Free -> action world
        Pressed _ _ _ -> pure blocked
        Dragging _ -> pure blocked
    down node press = whenFree false \world -> do
      clearPreviousPointer
      Ref.write false suppressClick
      when (node /= Care) do
        when (press.input /= MouseOrPen) view.feedback.clearFeedback
        if Sim.returning world
        then do
          let
            grabbed = Sim.grab connections node world
          save (Pressed node press DuringSettling) grabbed
          unless (Sim.returning grabbed) cancelFrame
        -- Wait for a drag so a tap lets the ripple finish.
        else save (Pressed node press FromIdle) world
      pure (node /= Care)

    describeMove { child, parent } =
      (describe child).label <> " connected to " <> (describe parent).label
    change departure world next bounds message = do
      Ref.modify_ (History.record layout) history
      announce message
      redraw { departure, world, drawing: layout { connections = next, bounds = bounds } }
    connect departure world child parent = case reconnect connections { child, parent } of
      Nothing -> pure false
      Just next -> do
        let
          bounds = moveBranch layout.canvas next child layout.bounds
        change departure world next bounds (describeMove { child, parent })
        pure true
    cycle child step = whenFree false \world ->
      maybe (pure false) (connect Nothing world child) (cycleParent connections child step)
    travel direction = whenFree false \world -> do
      stack <- Ref.read history
      case History.step direction layout stack of
        Nothing -> pure false
        Just next -> do
          Ref.write next.history history
          announce case direction of
            History.Undo -> "Undid last change"
            History.Redo -> "Redid last change"
          departure <- pencilMove next.value.connections
          redraw { departure, world, drawing: next.value }
          pure true
    pencilMove next = case parentOf connections JustDraw, parentOf next JustDraw of
      Just Art, Just Play -> exploration.departure
      Just Play, Just Art -> exploration.departure
      _, _ -> pure Nothing
    activate node = whenFree unit \world -> exploration.inviting >>= choose world
      where
      choose world inviting
        | inviting && (node == Art || node == Care) = do
          departure <- exploration.departure
          void $ connect departure world JustDraw Art
        | node == Art = exploration.art
        | node == Play = exploration.play
        | node == Care = care world
        | otherwise = exploration.cancel
    care world =
      if view.rearranged
      then do
        departure <- pencilMove original
        change departure world original originalBounds "Back to original connections"
        unless environment.reduced $ setClass canvas "restored" true
      else do
        seed <- randomSeed
        let
          result = shuffle seed layout.canvas layout.bounds
          moves = intercalate ". " (map describeMove result.moves)
        unless (Array.null result.moves) $ change Nothing world result.connections result.layout
          ("Connections shuffled. " <> moves <> ".")

    finish reason id now = do
      { phase, world } <- Ref.read state
      case phase of
        Pressed _ press origin -> when (matches press) do
          when (reason == Cancelled) $ Ref.write true suppressClick
          case origin of
            FromIdle -> save Free world *> view.restoreFeedback
            DuringSettling -> release world
        Dragging active@{ branch, press, movement } -> when (matches press) do
          -- Only flush unseen input. An extra physics step can change the visible target.
          scrollY <- Pixels <$> Window.scrollY win
          let
            drop pose target = do
              joined <- case reason, target of
                Released, Just choice ->
                  connect Nothing (Sim.release target pose) branch.node choice.node
                _, _ -> pure false
              unless joined do
                unless environment.reduced $ view.render Nothing (map _.pose (Sim.placements pose))
                release pose
          if movement.position == active.drawn && scrollY == movement.scrollY
          then drop world active.preview
          else do
            { pose, target } <- updateDrag now scrollY world active
            drop pose target
        Free -> unless (Sim.returning world) do
          clearPreviousPointer
          when (not (isJust id) && Sim.animating world) reset
      where
      matches press = maybe true (runFn2 samePointerImpl press.id) id
      release pose = do
        view.release
        if environment.reduced
        then reset
        else do
          save Free (Sim.startSettling (Milliseconds now) (Sim.release Nothing pose))
          requestFrame

    move event position snapshot = do
      { phase, world } <- Ref.read state
      case phase of
        Pressed node press origin -> when (fromOwner press) case Gesture.intent press position of
          Tap -> pure unit
          Scroll -> finish Cancelled (Just id) snapshot.now
          Drag -> do
            Ref.write true suppressClick
            let
              branch = { node, availableParents: availableParents connections node }
              movement = Gesture.startDrag position snapshot.now snapshot.scrollY
              grabbed = case origin of
                FromIdle -> Sim.grab connections node world
                DuringSettling -> world
            exploration.cancel
            view.hold node branch.availableParents
            advance grabbed { branch, press, movement, drawn: press.start, preview: Nothing }
        Dragging active@{ press, movement } ->
          when (fromOwner press && Gesture.shouldMove press movement position snapshot.now) do
            advance world (active { movement = movement { position = position } })
        Free -> unless (Sim.returning world) $ hover world event position snapshot
      where
      id = Pointer.pointerId event
      fromOwner press = runFn2 samePointerImpl press.id id
      advance pose active = save (Dragging active) pose *> requestFrame

    dispose = do
      exploration.cancel
      cancelFrame
      { phase } <- Ref.read state
      case phase of
        Pressed _ _ _ -> Ref.write true suppressClick
        Free -> pure unit
        Dragging _ -> pure unit
      view.rest
      view.feedback.clearFeedback
