module Browser.Interaction (start) where

import Prelude

import Browser.Feedback (setClass)
import Browser.Gesture (GrabTarget(..), Intent(..), Press)
import Browser.Gesture as Gesture
import Browser.Startup as Startup
import Browser.View as View
import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_, intercalate)
import Data.Function.Uncurried (Fn2, runFn2)
import Data.Int as Int
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for, traverse)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn2, mkEffectFn2, runEffectFn2)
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
import Physics.Spacing as Spacing
import Random.LCG (randomSeed)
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
import Web.UIEvent.FocusEvent.EventTypes (focusin, focusout)
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Web.UIEvent.MouseEvent as Mouse

type BrowserSnapshot = { now :: RAF.Timestamp, height :: Distance, scrollY :: Distance }

type Update = { drawing :: View.Drawing, world :: Sim.World, departure :: Maybe Position }

type ControllerConfig =
  { window :: Window.Window
  , suppressClick :: Ref.Ref Boolean
  , history :: Ref.Ref (History.History View.Drawing)
  , redraw :: Update -> Effect Unit
  , previous :: Maybe Update
  , view :: View.View
  }

type Handlers =
  { view :: View.View
  , down :: Node -> Press -> Effect Boolean
  , whenIdle :: (View.View -> Effect Unit) -> Effect Unit
  , clearPreviousPointer :: Effect Unit
  , move :: Pointer.PointerEvent -> Position -> BrowserSnapshot -> Effect Unit
  , finish :: InteractionEnd -> Maybe Pointer.PointerId -> RAF.Timestamp -> Effect Unit
  , scrolled :: BrowserSnapshot -> Effect Unit
  , cycle :: Node -> Direction -> Effect Boolean
  , activate :: Node -> Effect Unit
  , tap :: Node -> Effect Unit
  , dismiss :: Effect Unit
  , travel :: History.Direction -> Effect Boolean
  , dispose :: Effect Unit
  }

foreign import observeSwipeImpl :: EffectFn2 Element (EffectFn2 Offset Offset Unit) Unit
foreign import supportsHoverImpl :: Effect Boolean
foreign import isPointerClickImpl :: Event.Event -> Boolean
foreign import samePointerImpl :: Fn2 Pointer.PointerId Pointer.PointerId Boolean

samePointer :: Pointer.PointerId -> Pointer.PointerId -> Boolean
samePointer first second = runFn2 samePointerImpl first second

data InteractionEnd = Released | Cancelled
  derive (Eq)

data PressOrigin = FromIdle | DuringSettling

type DraggedBranch = { node :: Node, availableParents :: Array Node }

type ActiveDrag =
  { branch :: DraggedBranch
  , press :: Press
  , movement :: Gesture.Drag
  , drawn :: Position
  , preview :: Maybe Spacing.ConnectionPreview
  }

data Phase = Idle | Pressed Node Press PressOrigin | Dragging ActiveDrag | Settling Sim.Settling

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
  for_ canvas \element -> View.bindPage element >>= flip for_ (installListeners win element)

installListeners :: Window.Window -> Element -> View.Page -> Effect Unit
installListeners win canvas bindings = do
  doc <- Window.document win
  seed <- randomSeed
  activeHandlers <- Ref.new Nothing
  history <- Ref.new History.empty
  -- A resize can replace the controller before the click arrives
  suppressClick <- Ref.new false
  listen { doc, seed, activeHandlers, history, suppressClick }
  where
  page = Window.toEventTarget win
  graph = Element.toEventTarget canvas
  on target kind handle = do
    listener <- Target.eventListener handle
    Target.addEventListener kind listener false target
  targetElement event = Event.target event >>= Element.fromEventTarget
  nodeForElement target = do
    key <- Element.closest (QuerySelector "li") target >>= traverse Element.id
    pure (key >>= nodeForKey)
  withEventNode event action = for_ (targetElement event) \target ->
    nodeForElement target >>= flip for_ (action target)
  highlightHoveredNode view target = nodeForElement target >>= case _ of
    Nothing -> view.restoreFeedback
    Just node -> view.feedback.highlightPath (Just node)

  listen { doc, seed, activeHandlers, history, suppressClick } = do
    Startup.observe canvas \settings -> rebuild settings Nothing
    runEffectFn2 observeSwipeImpl canvas $ mkEffectFn2 \first second -> withActive \handlers ->
      when (handlers.view.environment.viewport == Mobile) do
        for_ (Gesture.swipeDirection first second) (void <<< handlers.travel)
    onPointer graph PointerEvents.pointerdown \handlers e position snapshot -> do
      let
        extraTouch = Gesture.isTouch (Pointer.pointerType e) && not (Pointer.isPrimary e)
      when (extraTouch && handlers.view.environment.viewport == Mobile) do
        handlers.finish Cancelled Nothing snapshot.now
        Ref.write true suppressClick
      when (Pointer.isPrimary e && Mouse.button (Pointer.toMouseEvent e) == 0) do
        withEventNode (Pointer.toEvent e) \target node -> do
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
    onPointer page PointerEvents.pointermove _.move
    on graph PointerEvents.pointerover \event -> for_ (Pointer.fromEvent event) \e -> do
      supportsHover <- supportsHoverImpl
      let
        hoverEnabled = supportsHover && not (Gesture.isTouch (Pointer.pointerType e))
      setClass canvas "hover-enabled" hoverEnabled
      when hoverEnabled $ withIdleView \view ->
        for_ (targetElement event) (highlightHoveredNode view)
    on graph PointerEvents.pointerleave \_ -> do
      withActive _.clearPreviousPointer
      setClass canvas "hover-enabled" false
      withIdleView _.restoreFeedback
    on graph focusin \_ -> do
      withIdleView _.restoreFeedback
      withActive _.view.revealFocus
    on graph focusout \_ -> withIdleView _.restoreFeedback
    on (Document.toEventTarget doc) (EventType "visibilitychange") \_ -> do
      cancelInteraction Nothing
      withIdleView _.restoreFeedback
    onPointer page PointerEvents.pointerup \handlers e position snapshot -> do
      handlers.move e position snapshot
      handlers.finish Released (Just (Pointer.pointerId e)) snapshot.now
    for_ [ PointerEvents.pointercancel, PointerEvents.lostpointercapture ] \kind ->
      on page kind \event -> for_ (Pointer.fromEvent event) \e ->
        cancelInteraction $ Just $ Pointer.pointerId e
    on page blur \_ -> cancelInteraction Nothing
    on page keydown \event -> for_ (Keyboard.fromEvent event) \e -> do
      when (Keyboard.key e == "Escape") do
        cancelInteraction Nothing
        withActive _.dismiss
      let
        shortcut = Keyboard.key e == "z" || Keyboard.key e == "Z"
        modified = Keyboard.ctrlKey e /= Keyboard.metaKey e
      when (shortcut && modified && not (Keyboard.altKey e || Keyboard.isComposing e)) do
        for_ (targetElement event) \target -> do
          editor <- Element.closest
            (QuerySelector "input, textarea, select, [contenteditable], [role=textbox]") target
          unless (isJust editor) $ withActive \handlers -> do
            let
              direction = if Keyboard.shiftKey e then History.Redo else History.Undo
            changed <- handlers.travel direction
            when changed $ Event.preventDefault event
    on graph keydown \event -> for_ (Keyboard.fromEvent event) \e -> unless
        (Keyboard.metaKey e || Keyboard.altKey e || Keyboard.ctrlKey e || Keyboard.isComposing e)
      $ withEventNode event \_ node -> withActive \handlers -> do
          let
            move direction = Event.preventDefault event *> handlers.view.moveFocus node direction
            cycle step = handlers.cycle node step >>= flip when (Event.preventDefault event)
          case Keyboard.key e, Keyboard.shiftKey e of
            "ArrowLeft", false -> move (Towards Left)
            "ArrowRight", false -> move (Towards Right)
            "ArrowUp", false -> move (Towards Up)
            "ArrowDown", false -> move (Towards Down)
            "Home", false -> move Home
            key, false
              | (node == Art || node == Play) && (key == " " || key == "Enter") -> do
                Event.preventDefault event
                unless (Keyboard.repeat e) (handlers.activate node)
            "ArrowLeft", true -> cycle Previous
            "ArrowRight", true -> cycle Next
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
    on page (EventType "scroll") \_ -> withActive \handlers ->
      readBrowserSnapshot win >>= handlers.scrolled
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
      RAF.performanceNow >>= handlers.finish Cancelled id

    rebuild settings@{ mobile, reduced } update = do
      prior <- Ref.read activeHandlers
      for_ prior _.dispose
      let
        requested = (_.drawing <$> update) <|> (_.view.drawing <$> prior)
        previousGraph = maybe original _.view.drawing.connections prior
      measured <- View.createView bindings { viewport, reduced, seed, previousGraph } requested
      handlers <- for measured \view ->
        createHandlers { window: win, suppressClick, history, redraw, previous: update, view }
      Ref.write handlers activeHandlers
      setClass canvas "interactive" (isJust handlers)
      for_ handlers _.view.revealFocus
      where
      viewport = if mobile then Mobile else Desktop
      redraw = rebuild settings <<< Just

    onPointer target kind handle = on target kind \event -> for_ (Pointer.fromEvent event) \e ->
      withActive \handlers -> do
        snapshot <- readBrowserSnapshot win
        let
          mouse = Pointer.toMouseEvent e
          position = Position
            { x: Int.toNumber (Mouse.clientX mouse), y: Int.toNumber (Mouse.clientY mouse) }
        handle handlers e position snapshot

createHandlers :: ControllerConfig -> Effect Handlers
createHandlers { window: win, suppressClick, history, redraw, previous, view } = do
  exploration <- Playback.create view
  previousPointer <- Ref.new Nothing
  state <- Ref.new idle
  pendingFrame <- Ref.new Nothing
  initialize { exploration, previousPointer, state, pendingFrame }
  where
  layout@{ connections, originalBounds } = view.drawing
  environment = view.environment
  home = Sim.prepare environment layout.bounds
  idle = { phase: Idle, world: home }

  initialize { exploration, previousPointer, state, pendingFrame } = do
    case previous of
      Nothing -> reset
      Just { world: source, departure }
        | environment.reduced -> reset
        | otherwise -> do
          now <- RAF.performanceNow
          let
            fixed = JustDraw <$ departure
            world = Sim.retarget { previous: source, destination: home, fixed }
            settling = Sim.startSettling (Milliseconds now) world
          view.beginReturn
          render (Settling settling) world
          requestFrame
    for_ (previous >>= _.departure) exploration.fly
    pure
      { view
      , down
      , whenIdle
      , clearPreviousPointer
      , move
      , finish
      , scrolled
      , cycle
      , activate
      , tap: \node -> whenFree unit \_ _ -> view.feedback.tap node
      , dismiss: exploration.cancel
      , travel
      , dispose
      }
    where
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
        let
          local = view.localPoint point scrollY
        lastPoint <- Ref.read previousPointer
        Ref.write (Just local) previousPointer
        for_ lastPoint \from -> do
          let
            next = Sim.hover world (Milliseconds now) from local
          save Idle next
          when (Sim.animating next) requestFrame
      where
      moves = Event.type_ (Pointer.toEvent event) == PointerEvents.pointermove
      hovering = Pointer.isPrimary event && Mouse.buttons (Pointer.toMouseEvent event) == 0
      mouseLike = not (Gesture.isTouch (Pointer.pointerType event))

    tick snapshot = do
      { phase, world } <- Ref.read state
      case phase of
        Idle -> tickHover phase world
        Pressed _ _ FromIdle -> tickHover phase world
        Pressed _ _ DuringSettling -> do
          let
            next = Sim.continueReturn now world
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
          { pose, items, target, step } <- updateDrag snapshot.now scrollY world active
          let
            connection = target <#> \choice -> { child: branch.node, parent: choice.node }
            tracked =
              active { movement = step.movement, drawn = movement.position, preview = target }
          save (Dragging tracked) pose
          view.render connection (map (maybe _.pose Spacing.highlight target) items)
          when (step.tracking || Sim.animating pose) requestFrame
        Settling settling -> case Sim.settle now settling world of
          -- Tab may have moved focus to a different branch during the return
          Nothing -> reset *> view.revealFocus
          Just next -> render phase next *> requestFrame
      where
      now = Milliseconds snapshot.now
      tickHover phase world =
        if Sim.animating next
        then render phase next *> requestFrame
        else save phase next *> view.rest
        where
        next = Sim.tickHover world now

    updateDrag now scrollY world { branch, press, movement, preview } = do
      next <-
        Sim.drag world { now: time, pointer, elapsed: step.elapsed, target: map _.node preview }
      let
        pose = Sim.continueReturn time next
        items = Sim.placements pose
      pure { pose, items, target: targetFor items, step }
      where
      pointer = Gesture.dragOffset press movement.position scrollY
      step = Gesture.trackMovement press movement now scrollY
      time = Milliseconds now
      targetFor items
        | Array.null branch.availableParents = Nothing
        | otherwise =
          Spacing.placeTargetLabel environment items preview <$> Magnet.selectTarget intent items
          where
          intent =
            { viewport: environment.viewport
            , pointer: view.localPoint movement.position scrollY
            , travel: distance pointer
            , held: branch.node
            , previous: map _.node preview
            , availableParents: branch.availableParents
            }

    scrolled snapshot = do
      clearPreviousPointer
      { phase } <- Ref.read state
      case phase of
        Dragging active -> when (snapshot.scrollY /= active.movement.scrollY) requestFrame
        Pressed _ _ _ -> pure unit
        Settling _ -> pure unit
        Idle -> view.restoreFeedback
    whenIdle action = do
      { phase } <- Ref.read state
      case phase of
        Idle -> action view
        Pressed _ _ _ -> pure unit
        Dragging _ -> pure unit
        Settling _ -> pure unit
    -- A branch can be picked up again mid-return, but only one pointer owns it at a time
    whenFree :: forall a. a -> (Sim.World -> Maybe Sim.Settling -> Effect a) -> Effect a
    whenFree blocked action = do
      { phase, world } <- Ref.read state
      case phase of
        Idle -> action world Nothing
        Settling settling -> action world (Just settling)
        Pressed _ _ _ -> pure blocked
        Dragging _ -> pure blocked
    down node press = whenFree false \world settling -> do
      clearPreviousPointer
      Ref.write false suppressClick
      when (node /= Care && Gesture.isTouch press.input) view.feedback.clearFeedback
      when (node /= Care) case settling of
        -- Wait for a drag so a tap lets the ripple finish
        Nothing -> save (Pressed node press FromIdle) world
        Just _ -> do
          let
            grabbed = Sim.grab connections node settling world
          save (Pressed node press DuringSettling) grabbed
          unless (Sim.returning grabbed) cancelFrame
      pure (node /= Care)

    describeMove { child, parent } =
      (describe child).label <> " connected to " <> (describe parent).label
    change departure world next bounds message = do
      Ref.modify_ (History.record layout) history
      view.announce message
      redraw { departure, world, drawing: layout { connections = next, bounds = bounds } }
    connect departure world child parent = case reconnect connections { child, parent } of
      Nothing -> pure false
      Just next -> do
        let
          bounds = moveBranch layout.canvas next child layout.bounds
        change departure world next bounds (describeMove { child, parent })
        pure true
    cycle child step = whenFree false \world _ ->
      maybe (pure false) (connect Nothing world child) (cycleParent connections child step)
    travel direction = whenFree false \world _ -> do
      stack <- Ref.read history
      case History.step direction layout stack of
        Nothing -> pure false
        Just next -> do
          Ref.write next.history history
          view.announce case direction of
            History.Undo -> "Undid last change"
            History.Redo -> "Redid last change"
          departure <- pencilMove next.value.connections
          redraw { departure, world, drawing: next.value }
          pure true
    pencilMove next = case parentOf connections JustDraw, parentOf next JustDraw of
      Just Art, Just Play -> exploration.departure
      Just Play, Just Art -> exploration.departure
      _, _ -> pure Nothing
    activate node = whenFree unit \world _ -> exploration.inviting >>= choose world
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
        view.celebrateRestore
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
            FromIdle -> save Idle world *> view.restoreFeedback
            DuringSettling -> release world
        Dragging active@{ branch, press, movement } -> when (matches press) do
          -- Only flush unseen input. An extra physics step can change the visible target.
          scrollY <- Pixels <$> Window.scrollY win
          { pose, target } <-
            if movement.position == active.drawn && scrollY == movement.scrollY
            then pure { pose: world, target: active.preview }
            else updateDrag now scrollY world active <#> \result ->
              { pose: result.pose, target: result.target }
          joined <- case reason, target of
            Released, Just choice ->
              connect Nothing (Sim.release target pose) branch.node choice.node
            Released, Nothing -> pure false
            Cancelled, _ -> pure false
          unless joined do
            unless environment.reduced $ view.render Nothing (map _.pose (Sim.placements pose))
            release pose
        Idle -> do
          clearPreviousPointer
          when (not (isJust id) && Sim.animating world) reset
        Settling _ -> pure unit
      where
      matches press = maybe true (samePointer press.pointerId) id
      release pose = do
        view.release
        if environment.reduced
        then reset
        else do
          let
            released = Sim.release Nothing pose
            settling = Sim.startSettling (Milliseconds now) released
          save (Settling settling) released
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
                FromIdle -> Sim.grab connections node Nothing world
                DuringSettling -> world
            exploration.cancel
            view.hold node branch.availableParents
            advance grabbed { branch, press, movement, drawn: press.start, preview: Nothing }
        Dragging active@{ press, movement } ->
          when (fromOwner press && Gesture.shouldMove press movement position snapshot.now) do
            advance world (active { movement = movement { position = position } })
        Settling _ -> pure unit
        Idle -> hover world event position snapshot
      where
      id = Pointer.pointerId event
      fromOwner press = samePointer press.pointerId id
      advance pose active = save (Dragging active) pose *> requestFrame

    dispose = do
      exploration.cancel
      cancelFrame
      { phase } <- Ref.read state
      case phase of
        Pressed _ _ _ -> Ref.write true suppressClick
        Idle -> pure unit
        Dragging _ -> pure unit
        Settling _ -> pure unit
      view.rest
      view.feedback.clearFeedback
