module Browser.Interaction (start) where

import Prelude

import Browser.Gesture (GrabTarget(..), Intent(..), Press, elapsedSince)
import Browser.Gesture as Gesture
import Browser.View as View
import Control.Alt ((<|>))
import Data.Array as Array
import Data.Foldable (for_, intercalate)
import Data.Function.Uncurried (Fn2, runFn2)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Time.Duration (Milliseconds(..))
import Data.Traversable (for, traverse)
import Effect (Effect)
import Effect.Ref as Ref
import Effect.Uncurried (EffectFn1, EffectFn2, mkEffectFn1, runEffectFn2)
import Graph.Connections (Direction(..), availableParents, cycleParent, original, reconnect)
import Graph.Geometry (Distance(..), Position(..), distance)
import Graph.Layout (Viewport(..))
import Graph.Model (Node(Care), describe, nodes)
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
import Web.UIEvent.KeyboardEvent as Keyboard
import Web.UIEvent.KeyboardEvent.EventTypes (keydown)
import Web.UIEvent.MouseEvent as Mouse

type BrowserSnapshot = { now :: RAF.Timestamp, height :: Distance, scrollY :: Distance }

type ControllerConfig =
  { window :: Window.Window
  , suppressClick :: Ref.Ref Boolean
  , redraw :: View.Drawing -> Sim.World -> Effect Unit
  , previous :: Maybe Sim.World
  , initialScroll :: Distance
  , view :: View.View
  }

type Handlers =
  { view :: View.View
  , down :: Node -> Press -> Effect Boolean
  , hover :: Position -> BrowserSnapshot -> Effect Unit
  , leave :: Effect Unit
  , move :: Pointer.PointerId -> Position -> BrowserSnapshot -> Effect Unit
  , finish :: InteractionEnd -> Maybe Pointer.PointerId -> RAF.Timestamp -> Effect Unit
  , scrolled :: BrowserSnapshot -> Effect Unit
  , cycle :: Node -> Direction -> Effect Boolean
  , reveal :: Node -> Effect Unit
  , care :: Effect Unit
  , dispose :: Effect Unit
  }

foreign import observeLayoutImpl ::
  EffectFn2 Element (EffectFn1 { mobile :: Boolean, reduced :: Boolean } Unit) Unit
foreign import isPointerClickImpl :: Event.Event -> Boolean
foreign import samePointerImpl :: Fn2 Pointer.PointerId Pointer.PointerId Boolean

samePointer :: Pointer.PointerId -> Pointer.PointerId -> Boolean
samePointer first second = runFn2 samePointerImpl first second

data InteractionEnd = Released | Cancelled

data DragUpdate = InputSample | AnimationFrame
  derive (Eq)

data PressOrigin = FromIdle | DuringSettling

type SettlingClock = { startedAt :: RAF.Timestamp, duration :: Milliseconds }

type DraggedBranch = { node :: Node, availableParents :: Array Node }

type ActiveDrag =
  { branch :: DraggedBranch
  , press :: Press
  , movement :: Gesture.Drag
  , preview :: Maybe Spacing.ConnectionPreview
  }

data Phase = Idle | Pressed Node Press PressOrigin | Dragging ActiveDrag | Settling SettlingClock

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
  for_ canvas (installListeners win)

installListeners :: Window.Window -> Element -> Effect Unit
installListeners win canvas = do
  seed <- randomSeed
  activeHandlers <- Ref.new Nothing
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
        previousGraph = _.view.drawing.connections <$> prior
      initialScroll <- Pixels <$> Window.scrollY win
      measured <- View.createView canvas { viewport, reduced, seed, previousGraph } requested
      handlers <- for measured \view ->
        createHandlers { window: win, suppressClick, redraw, previous, initialScroll, view }
      Ref.write handlers activeHandlers
      View.setClass canvas "interactive" (isJust handlers)
      withActive \next -> next.view.keyboardFocus >>= flip for_ next.reveal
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

    eventNode event action = for_ (Event.target event >>= Element.fromEventTarget) \target -> do
      key <- Element.closest (QuerySelector "li") target >>= traverse Element.id
      let
        nodeFor name = Array.find (\n -> (describe n).key == name) nodes
      for_ (key >>= nodeFor) (action target)
  runEffectFn2 observeLayoutImpl canvas (mkEffectFn1 (\settings -> rebuild settings Nothing))
  onPointer graph PointerEvents.pointerdown \handlers e position snapshot ->
    when (Pointer.isPrimary e && Mouse.button (Pointer.toMouseEvent e) == 0) do
      eventNode (Pointer.toEvent e) \target node -> do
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
  onPointer page PointerEvents.pointermove \handlers e position snapshot -> do
    handlers.move (Pointer.pointerId e) position snapshot
    when (Pointer.isPrimary e && Mouse.buttons (Pointer.toMouseEvent e) == 0)
      $ case Pointer.pointerType e of
        Pointer.Mouse -> handlers.hover position snapshot
        Pointer.Pen -> handlers.hover position snapshot
        Pointer.Touch -> pure unit
  on graph PointerEvents.pointerleave \_ -> withActive _.leave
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
  on graph keydown \event -> for_ (Keyboard.fromEvent event) \e ->
    unless (Keyboard.metaKey e || Keyboard.altKey e || Keyboard.ctrlKey e || Keyboard.isComposing e)
      do
        let
          move direction = eventNode event \_ node -> withActive \handlers -> do
            Event.preventDefault event
            handlers.view.moveFocus node direction
            -- Focusing an already focused button won't scroll it back into view
            case direction of
              Home -> when (node == Care) (handlers.reveal Care)
              Towards _ -> pure unit
          cycle step = eventNode event \_ node -> withActive \handlers -> do
            changed <- handlers.cycle node step
            when changed $ Event.preventDefault event
        case Keyboard.key e, Keyboard.shiftKey e of
          "ArrowLeft", false -> move (Towards Left)
          "ArrowRight", false -> move (Towards Right)
          "ArrowUp", false -> move (Towards Up)
          "ArrowDown", false -> move (Towards Down)
          "Home", false -> move Home
          "ArrowLeft", true -> cycle Previous
          "ArrowRight", true -> cycle Next
          _, _ -> pure unit
  on graph click \event -> eventNode event \_ node -> when (node == Care) (withActive _.care)
  scroll <- Target.eventListener \_ -> withActive \handlers ->
    readBrowserSnapshot win >>= handlers.scrolled
  Target.addEventListenerWithOptions (EventType "scroll") scroll
    { capture: false, once: false, passive: true } page
  on graph dragstart Event.preventDefault
  suppress <- Target.eventListener \event -> when (isPointerClickImpl event) do
    blocked <- Ref.modify' (\previous -> { state: false, value: previous }) suppressClick
    when blocked do
      Event.preventDefault event
      Event.stopImmediatePropagation event
  Target.addEventListener click suppress true graph

createHandlers :: ControllerConfig -> Effect Handlers
createHandlers config = do
  let
    { window: win, suppressClick, redraw, previous, view } = config
    { connections, layout, originalLayout } = view.drawing
    Pixels initialScroll = config.initialScroll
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
    leave = Ref.write Nothing previousPointer
    reset = do
      leave
      cancelFrame
      Ref.write idle state
      view.rest
    localPoint (Position point) (Pixels scroll) = do
      let
        Position origin = view.origin
      Position { x: point.x - origin.x, y: point.y - origin.y + scroll - initialScroll }
    render phase world = do
      Ref.write { phase, world } state
      view.render Nothing (Sim.placements world)
    hover point { now, scrollY } = unless environment.reduced do
      { phase, world } <- Ref.read state
      case phase of
        Idle -> do
          let
            local = localPoint point scrollY
          lastPoint <- Ref.read previousPointer
          Ref.write (Just local) previousPointer
          for_ lastPoint \from -> do
            let
              next = Sim.hover world (Milliseconds now) from local
            Ref.write { phase, world: next } state
            when (Sim.rippling next) requestFrame
        Pressed _ _ _ -> pure unit
        Dragging _ -> pure unit
        Settling _ -> pure unit
    tickHover phase world now = do
      let
        next = Sim.tickHover world now
      if Sim.rippling next
      then render phase next *> requestFrame
      else do
        Ref.write { phase, world: next } state
        view.rest
    tick snapshot = do
      { phase, world } <- Ref.read state
      case phase of
        Idle -> tickHover phase world (Milliseconds snapshot.now)
        Pressed _ _ FromIdle -> tickHover phase world (Milliseconds snapshot.now)
        Pressed _ _ DuringSettling -> do
          let
            next = Sim.continueReturn (Milliseconds snapshot.now) world
          render phase next
          when (Sim.returning next) requestFrame
        Dragging active -> updateDrag AnimationFrame snapshot world active
        Settling settling -> tickSettling snapshot.now world settling

    previewDrag now world { branch, press, movement, preview } = do
      let
        time = Milliseconds now
        pose = Sim.continueReturn time (Sim.paint time world)
        placements = Sim.placements pose
        target
          | Array.null branch.availableParents = Nothing
          | otherwise = do
            let
              items = Spacing.locate layout.bounds placements
              intent =
                { viewport: environment.viewport
                , pointer: localPoint movement.position movement.scrollY
                , travel: distance (Gesture.dragOffset press movement.position movement.scrollY)
                , held: branch.node
                , previous: map _.node preview
                , availableParents: branch.availableParents
                }
            Spacing.placeTargetLabel environment items preview <$> Magnet.selectTarget intent items
      { pose, placements, target }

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
      then Ref.write { phase: Dragging tracked, world: next } state *> requestFrame
      else do
        let
          { pose, placements, target } = previewDrag snapshot.now next tracked
          connection = target <#> \choice -> { child: branch.node, parent: choice.node }
        Ref.write { phase: Dragging (tracked { preview = target }), world: pose } state
        view.render connection case target of
          Nothing -> placements
          Just choice -> Spacing.highlight choice placements
        let
          following = step.stationaryFor < followDuration || Sim.rippling pose || Sim.returning pose
        when (following && (scrolling || not environment.reduced)) requestFrame

    tickSettling now world settling = do
      let
        age = elapsedSince settling.startedAt now
      if age >= settling.duration
      then do
        reset
        -- Tab may have moved focus to a different branch during the return
        view.keyboardFocus >>= flip for_ reveal
      else do
        let
          next = Sim.settle world { age, duration: settling.duration }
        render (Settling settling) next
        requestFrame

    scrolled snapshot = do
      leave
      { phase, world } <- Ref.read state
      case phase of
        Dragging active -> when (snapshot.scrollY /= active.movement.scrollY)
          $ updateDrag InputSample snapshot world active
        Pressed _ _ _ -> pure unit
        Settling _ -> pure unit
        Idle -> pure unit
    down node press = do
      { phase, world } <- Ref.read state
      let
        begin origin initial = do
          Ref.write false suppressClick
          if node == Care
          then pure false
          else do
            Ref.write { phase: Pressed node press origin, world: initial } state
            pure true
      case phase of
        Idle -> do
          leave
          -- Wait for a drag so a tap lets the ripple finish
          begin FromIdle world
        Settling settling -> do
          let
            clock = { startedAt: Milliseconds settling.startedAt, duration: settling.duration }
            grabbed = Sim.grab connections node (Just clock) world
          accepted <- begin DuringSettling grabbed
          when (accepted && not (Sim.returning grabbed)) cancelFrame
          pure accepted
        Pressed _ _ _ -> pure false
        Dragging _ -> pure false
    describeMove { child, parent } =
      (describe child).label <> " connected to " <> (describe parent).label
    change world next bounds message = do
      view.announce message
      redraw (view.drawing { connections = next, layout = layout { bounds = bounds } }) world
    connect world child parent = case reconnect connections { child, parent } of
      Nothing -> pure false
      Just next -> do
        let
          bounds = moveBranch layout.canvas next child layout.bounds
        change world next bounds (describeMove { child, parent })
        pure true
    worldForReconnection = do
      { phase, world } <- Ref.read state
      pure case phase of
        Idle -> Just world
        Settling _ -> Just world
        Pressed _ _ _ -> Nothing
        Dragging _ -> Nothing
    cycle child step = do
      available <- worldForReconnection
      let
        changeParent =
          (\world -> connect world child) <$> available <*> cycleParent connections child step
      fromMaybe (pure false) changeParent
    reveal node = for_ (Array.find (\n -> n.node == node) layout.bounds) \{ bounds } -> do
      height <- Int.toNumber <$> Window.innerHeight win
      scrollY <- Window.scrollY win
      let
        Position marker = bounds.marker
        Position label = bounds.label.center
        Position origin = view.origin
        top = origin.y + initialScroll - scrollY
        low = top + min (marker.y - bounds.radius) (label.y - bounds.label.halfHeight)
        high = top + max (marker.y + bounds.radius) (label.y + bounds.label.halfHeight)
      when (low < 8.0 || high > height - 8.0)
        $ Window.scrollBy 0 (Int.round ((low + high - height) / 2.0)) win
    care = worldForReconnection >>= flip for_ \world ->
      if view.rearranged
      then change world original originalLayout.bounds "Original connections restored"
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
              settling = { startedAt: now, duration: Sim.settlingDuration pose }
            Ref.write { phase: Settling settling, world: Sim.release Nothing pose } state
            requestFrame
        matches press = maybe true (samePointer press.pointerId) id
      case phase of
        Pressed _ press origin -> when (matches press) do
          case reason of
            Cancelled -> Ref.write true suppressClick
            Released -> pure unit
          case origin of
            FromIdle -> Ref.write { phase: Idle, world } state
            DuringSettling -> release world
        Dragging active@{ branch, press } -> when (matches press) do
          -- A quick release can arrive before the first animation frame
          let
            result = previewDrag now world active
          joined <- case reason of
            Released -> case result.target of
              Nothing -> pure false
              Just choice -> connect (Sim.release result.target result.pose) branch.node choice.node
            Cancelled -> pure false
          unless joined do
            unless environment.reduced $ view.render Nothing result.placements
            release result.pose
        Idle -> do
          leave
          when (not (isJust id) && Sim.rippling world) reset
        Settling _ -> pure unit
    move id position snapshot = do
      { phase, world } <- Ref.read state
      let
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
        Idle -> pure unit
    dispose = do
      { phase } <- Ref.read state
      cancelFrame
      case phase of
        Pressed _ _ _ -> Ref.write true suppressClick
        Idle -> pure unit
        Dragging _ -> pure unit
        Settling _ -> pure unit
      view.rest
  case previous of
    Nothing -> reset
    Just _
      | environment.reduced -> reset
    Just source -> do
      now <- RAF.performanceNow
      let
        world = Sim.retarget { previous: source, destination: home }
        settling = { startedAt: now, duration: Sim.settlingDuration world }
      view.beginReturn
      render (Settling settling) world
      requestFrame
  pure { view, down, hover, leave, move, finish, scrolled, cycle, reveal, care, dispose }
