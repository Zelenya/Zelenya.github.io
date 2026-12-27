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
import Graph.Connections (Direction(..), availableParents, cycleParent, original, reconnect)
import Graph.Geometry (Distance(..), Offset, Position(..), distance)
import Graph.History as History
import Graph.Layout (Viewport(..))
import Graph.Model (Node(Art, Care), describe, nodeForKey)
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

type ControllerConfig =
  { window :: Window.Window
  , suppressClick :: Ref.Ref Boolean
  , history :: Ref.Ref (History.History View.Drawing)
  , redraw :: View.Drawing -> Sim.World -> Effect Unit
  , previous :: Maybe Sim.World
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
  , care :: Effect Unit
  , exploreArt :: Effect Unit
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

data DragUpdate = InputSample | AnimationFrame
  derive (Eq)

data PressOrigin = FromIdle | DuringSettling

type DraggedBranch = { node :: Node, availableParents :: Array Node }

type ActiveDrag =
  { branch :: DraggedBranch
  , press :: Press
  , movement :: Gesture.Drag
  , preview :: Maybe Spacing.ConnectionPreview
  }

data Phase = Idle | Pressed Node Press PressOrigin | Dragging ActiveDrag | Settling Sim.Settling

followDuration :: Milliseconds
followDuration = Milliseconds 335.0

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
  let
    page = Window.toEventTarget win
    graph = Element.toEventTarget canvas
    withActive action = Ref.read activeHandlers >>= flip for_ action
    rebuild settings@{ mobile, reduced } update = do
      prior <- Ref.read activeHandlers
      for_ prior _.dispose
      let
        viewport = if mobile then Mobile else Desktop
        redraw drawing world = rebuild settings (Just { drawing, world })
        previous = _.world <$> update
        requested = (_.drawing <$> update) <|> (_.view.drawing <$> prior)
        previousGraph = maybe original _.view.drawing.connections prior
      measured <- View.createView bindings { viewport, reduced, seed, previousGraph } requested
      handlers <- for measured \view ->
        createHandlers { window: win, suppressClick, history, redraw, previous, view }
      Ref.write handlers activeHandlers
      setClass canvas "interactive" (isJust handlers)
      for_ handlers _.view.revealFocus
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

    targetElement event = Event.target event >>= Element.fromEventTarget
    nodeForElement target = do
      key <- Element.closest (QuerySelector "li") target >>= traverse Element.id
      pure (key >>= nodeForKey)
    withEventNode event action = for_ (targetElement event) \target ->
      nodeForElement target >>= flip for_ (action target)
    withIdleView action = withActive \handlers -> handlers.whenIdle action
    highlightHoveredNode view target = nodeForElement target >>= case _ of
      Nothing -> view.restoreFeedback
      Just node -> view.feedback.highlightPath (Just node)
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
    when hoverEnabled $ withIdleView \view -> for_ (targetElement event) (highlightHoveredNode view)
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
      withActive _.view.art.cancel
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
            | node == Art && (key == " " || key == "Enter") -> do
              Event.preventDefault event
              unless (Keyboard.repeat e) handlers.exploreArt
          "ArrowLeft", true -> cycle Previous
          "ArrowRight", true -> cycle Next
          _, _ -> pure unit
  on graph click \event -> do
    withActive _.view.art.cancel
    withEventNode event \target node -> do
      when (node == Art) (withActive _.exploreArt)
      when (node == Care) (withActive _.care)
      -- A touch pointer leaves before click, and dragged clicks are suppressed in capture
      when (isPointerClickImpl event) do
        tapped <-
          Element.closest (QuerySelector "main:not(.hover-enabled) :is(.project, .link)") target
        -- Let the focus scroll settle before starting the one-shot highlight
        when (isJust tapped) $ void $ RAF.requestAnimationFrame \_ -> withIdleView \view ->
          view.feedback.tap node
  on page (EventType "scroll") \_ -> withActive \handlers ->
    readBrowserSnapshot win >>= handlers.scrolled
  on graph dragstart Event.preventDefault
  suppress <- Target.eventListener \event -> when (isPointerClickImpl event) do
    blocked <- Ref.modify' (\previous -> { state: false, value: previous }) suppressClick
    when blocked do
      Event.preventDefault event
      Event.stopImmediatePropagation event
  Target.addEventListener click suppress true graph

createHandlers :: ControllerConfig -> Effect Handlers
createHandlers { window: win, suppressClick, history, redraw, previous, view } = do
  let
    layout@{ connections, originalBounds } = view.drawing
    environment = view.environment
    home = Sim.prepare environment layout.bounds
    idle = { phase: Idle, world: home }
  previousPointer <- Ref.new Nothing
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
    hover world event point { now, scrollY } = do
      let
        moves = Event.type_ (Pointer.toEvent event) == PointerEvents.pointermove
        hovering = Pointer.isPrimary event && Mouse.buttons (Pointer.toMouseEvent event) == 0
        mouseLike = not (Gesture.isTouch (Pointer.pointerType event))
      when (moves && hovering && mouseLike && not environment.reduced) do
        let
          local = view.localPoint point scrollY
        lastPoint <- Ref.read previousPointer
        Ref.write (Just local) previousPointer
        for_ lastPoint \from -> do
          let
            next = Sim.hover world (Milliseconds now) from local
          save Idle next
          when (Sim.rippling next) requestFrame
    tick snapshot = do
      { phase, world } <- Ref.read state
      let
        now = Milliseconds snapshot.now
        tickHover = do
          let
            next = Sim.tickHover world now
          if Sim.rippling next
          then render phase next *> requestFrame
          else save phase next *> view.rest
      case phase of
        Idle -> tickHover
        Pressed _ _ FromIdle -> tickHover
        Pressed _ _ DuringSettling -> do
          let
            next = Sim.continueReturn now world
          render phase next
          when (Sim.returning next) requestFrame
        Dragging active -> updateDrag AnimationFrame snapshot world active
        Settling settling -> case Sim.settle now settling world of
          -- Tab may have moved focus to a different branch during the return
          Nothing -> reset *> view.revealFocus
          Just next -> render phase next *> requestFrame

    previewDrag now world { branch, press, movement, preview } = do
      let
        time = Milliseconds now
        pose = Sim.continueReturn time (Sim.paint time world)
        items = Sim.placements pose
        target
          | Array.null branch.availableParents = Nothing
          | otherwise = do
            let
              intent =
                { viewport: environment.viewport
                , pointer: view.localPoint movement.position movement.scrollY
                , travel: distance (Gesture.dragOffset press movement.position movement.scrollY)
                , held: branch.node
                , previous: map _.node preview
                , availableParents: branch.availableParents
                }
            Spacing.placeTargetLabel environment items preview <$> Magnet.selectTarget intent items
      { pose, items, target }

    updateDrag update snapshot world active@{ branch, press, movement, preview } = do
      let
        Pixels scrollBy = Gesture.autoScroll press movement
          { now: snapshot.now, height: snapshot.height, previewing: isJust preview }
        -- Keep scrolling even when one frame's movement rounds to zero
        scrolling = environment.viewport == Mobile && scrollBy /= 0.0
      scrollY <-
        if scrolling
        then Window.scrollBy 0 (Int.round scrollBy) win *> (Pixels <$> Window.scrollY win)
        else pure snapshot.scrollY
      let
        pointer = Gesture.dragOffset press movement.position scrollY
        step = Gesture.trackMovement movement snapshot.now scrollY
        tracked = active { movement = step.movement }
      next <-
        if not step.paused || environment.reduced
        then Sim.drag (if step.resuming then Sim.resume world else world)
          { elapsed: step.elapsed, pointer, still: step.stationaryFor, target: map _.node preview }
        else case update of
          InputSample -> pure (Sim.nudge world pointer step.stationaryFor)
          AnimationFrame -> pure (Sim.follow world step.stationaryFor)
      if update == InputSample && not environment.reduced
      then save (Dragging tracked) next *> requestFrame
      else do
        let
          { pose, items, target } = previewDrag snapshot.now next tracked
          connection = target <#> \choice -> { child: branch.node, parent: choice.node }
        save (Dragging (tracked { preview = target })) pose
        view.render connection (map (maybe _.pose Spacing.highlight target) items)
        let
          following = step.stationaryFor < followDuration || Sim.rippling pose || Sim.returning pose
        when (following && (scrolling || not environment.reduced)) requestFrame

    scrolled snapshot = do
      clearPreviousPointer
      { phase, world } <- Ref.read state
      case phase of
        Dragging active -> when (snapshot.scrollY /= active.movement.scrollY)
          $ updateDrag InputSample snapshot world active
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
    change world next bounds message = do
      Ref.modify_ (History.record layout) history
      view.announce message
      redraw (layout { connections = next, bounds = bounds }) world
    connect world child parent = case reconnect connections { child, parent } of
      Nothing -> pure false
      Just next -> do
        let
          bounds = moveBranch layout.canvas next child layout.bounds
        change world next bounds (describeMove { child, parent })
        pure true
    cycle child step = whenFree false \world _ ->
      maybe (pure false) (connect world child) (cycleParent connections child step)
    travel direction = whenFree false \world _ -> do
      stack <- Ref.read history
      case History.step direction layout stack of
        Nothing -> pure false
        Just next -> do
          Ref.write next.history history
          view.announce case direction of
            History.Undo -> "Undid last change"
            History.Redo -> "Redid last change"
          redraw next.value world
          pure true
    care = whenFree unit \world _ ->
      if view.rearranged
      then do
        change world original originalBounds "Back to original connections"
        view.celebrateRestore
      else do
        seed <- randomSeed
        let
          result = shuffle seed layout.canvas layout.bounds
          moves = intercalate ". " (map describeMove result.moves)
        unless (Array.null result.moves)
          $ change world result.connections result.layout ("Connections shuffled. " <> moves <> ".")

    finish reason id now = do
      { phase, world } <- Ref.read state
      let
        release pose = do
          view.release
          if environment.reduced
          then reset
          else do
            let
              settling = Sim.startSettling (Milliseconds now) pose
            save (Settling settling) (Sim.release Nothing pose)
            requestFrame
        matches press = maybe true (samePointer press.pointerId) id
      case phase of
        Pressed _ press origin -> when (matches press) do
          when (reason == Cancelled) $ Ref.write true suppressClick
          case origin of
            FromIdle -> save Idle world *> view.restoreFeedback
            DuringSettling -> release world
        Dragging active@{ branch, press } -> when (matches press) do
          -- A quick release can arrive before the first animation frame
          let
            result = previewDrag now world active
          joined <- case reason, result.target of
            Released, Just choice ->
              connect (Sim.release result.target result.pose) branch.node choice.node
            Released, Nothing -> pure false
            Cancelled, _ -> pure false
          unless joined do
            unless environment.reduced $ view.render Nothing (map _.pose result.items)
            release result.pose
        Idle -> do
          clearPreviousPointer
          when (not (isJust id) && Sim.rippling world) reset
        Settling _ -> pure unit
    move event position snapshot = do
      { phase, world } <- Ref.read state
      let
        id = Pointer.pointerId event
        fromOwner press = samePointer press.pointerId id
        advance = updateDrag InputSample snapshot
      case phase of
        Pressed node press origin -> when (fromOwner press) case Gesture.intent press position of
          Tap -> pure unit
          Scroll -> finish Cancelled (Just id) snapshot.now
          Drag -> do
            Ref.write true suppressClick
            let
              branch = { node, availableParents: availableParents connections node }
              grabbed = case origin of
                FromIdle -> Sim.grab connections node Nothing world
                DuringSettling -> world
            view.art.cancel
            view.hold node branch.availableParents
            advance grabbed
              { branch
              , press
              , movement: Gesture.startDrag position snapshot.now snapshot.scrollY
              , preview: Nothing
              }
        Dragging active@{ press, movement } ->
          when (fromOwner press && Gesture.shouldMove press movement position snapshot.now) do
            advance world (active { movement = movement { position = position } })
        Settling _ -> pure unit
        Idle -> hover world event position snapshot
    dispose = do
      view.art.cancel
      cancelFrame
      { phase } <- Ref.read state
      case phase of
        Pressed _ _ _ -> Ref.write true suppressClick
        Idle -> pure unit
        Dragging _ -> pure unit
        Settling _ -> pure unit
      view.rest
      view.feedback.clearFeedback
  case previous of
    Nothing -> reset
    Just source
      | environment.reduced -> reset
      | otherwise -> do
        now <- RAF.performanceNow
        let
          world = Sim.retarget { previous: source, destination: home }
          settling = Sim.startSettling (Milliseconds now) world
        view.beginReturn
        render (Settling settling) world
        requestFrame
  pure
    { view
    , down
    , whenIdle
    , clearPreviousPointer
    , move
    , finish
    , scrolled
    , cycle
    , care
    , exploreArt: whenFree unit \_ _ -> view.art.explore
    , travel
    , dispose
    }
