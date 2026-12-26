module Physics.Simulation
  ( World
  , Environment
  , Settling
  , prepare
  , grab
  , retarget
  , continueReturn
  , returning
  , nudge
  , resume
  , hover
  , tickHover
  , rippling
  , drag
  , follow
  , release
  , settlingDuration
  , settle
  , paint
  , placements
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Nullable (null, notNull)
import Data.Number (pow)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Uncurried (runEffectFn3)
import Graph.Connections (Connections, parentOf)
import Graph.Geometry
  ( Distance(..)
  , Offset(..)
  , Position(..)
  , Velocity(..)
  , addOffsets
  , distance
  , limit
  , scale
  , offsetFrom
  , stationary
  , translate
  , zeroOffset
  )
import Graph.Layout (Viewport)
import Graph.Model (Node(..))
import Hylograph.Forces.Contain as Contain
import Hylograph.Forces.Link as Link
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Forces.Node as Node
import Hylograph.Forces.Random as Random
import Hylograph.Forces.RectCollide as RectCollide
import Hylograph.Forces.Tick as Tick
import Hylograph.Forces.Towards as Towards
import Physics.Labels as Labels
import Physics.Magnet as Magnet
import Physics.Motion as Motion
import Physics.Ripple as Ripple
import Physics.Spacing (Measured, NodeBounds, Placement)
import Physics.Spacing as Spacing

type Environment =
  { width :: Number, height :: Number, gutter :: Number, viewport :: Viewport, reduced :: Boolean }

type Settling = { age :: Milliseconds, duration :: Milliseconds }

type NodeState =
  { node :: Node
  , home :: NodeBounds
  , labelAdjustment :: Spacing.LabelAdjustment
  , labelShift :: Offset
  , wave :: Ripple.Wave
  , relation :: Motion.Relation
  , start :: Offset
  , nodeOffset :: Offset
  , velocity :: Velocity
  }

type Spring = Link.Endpoints (restLength :: Distance)

type Particle = Node.Node (Node.Pinnable (body :: NodeState))

newtype World =
  World
    { environment :: Environment
    , region :: Contain.Region
    , simulated :: Array NodeState
    , displayed :: Array NodeState
    , interrupted ::
        Maybe { startedAt :: Milliseconds, duration :: Milliseconds, origins :: Array NodeState }
    , pending :: Maybe Milliseconds
    , paintedAt :: Milliseconds
    , links :: Array Spring
    , maxDragDistance :: Distance
    }

prepare :: Environment -> Array Measured -> World
prepare environment measured =
  let
    canvasPadding = 4.0
    region = Contain.rectangle canvasPadding canvasPadding (environment.width - canvasPadding)
      (environment.height - canvasPadding)
    body { node, bounds } =
      { node
      , home: bounds
      , labelAdjustment: Spacing.noAdjustment
      , labelShift: zeroOffset
      , wave: Ripple.Ready
      , relation: Motion.Independent
      , start: zeroOffset
      , nodeOffset: zeroOffset
      , velocity: stationary
      }
    simulated = map body measured
  in
    World
      { environment
      , region
      , simulated
      , displayed: simulated
      , interrupted: Nothing
      , pending: Nothing
      , paintedAt: mempty
      , links: []
      , maxDragDistance: Pixels 0.0
      }

follows :: NodeState -> Boolean
follows = Motion.isDescendant <<< _.relation

springs :: Connections -> Array NodeState -> Array Spring
springs connections simulated = Array.catMaybes (Array.mapWithIndex connect simulated)
  where
  connect childIndex child
    | not (follows child) = Nothing
    | otherwise = do
      parent <- parentOf connections child.node
      source <- Array.findIndex (\body -> body.node == parent) simulated
      parentBody <- Array.index simulated source
      let
        restLength = distance (offsetFrom parentBody.home.marker child.home.marker)
      pure { source, target: childIndex, restLength }

grab ::
  Connections ->
  Node ->
  Maybe { startedAt :: Milliseconds, duration :: Milliseconds } ->
  World ->
  World
grab connections held settling (World world) =
  let
    -- Grab the dot where it appears and let the ring finish without moving it again
    grip body = case body.wave of
      Ripple.Passing began _ ->
        (applyWave world.region world.paintedAt body) { wave = Ripple.Passing began zeroOffset }
      Ripple.Ready -> body
      Ripple.Latched -> body
    simulated = world.displayed <#> \displayedBody ->
      let
        relation = Motion.relation connections held displayedBody.node
        body = if relation == Motion.Held then grip displayedBody else displayedBody
      in
        body { start = body.nodeOffset, velocity = stationary, relation = relation }
    displaced body = body.relation
      == Motion.Independent
      && (body.nodeOffset /= zeroOffset || body.labelShift /= zeroOffset)
    interrupted = settling >>= \{ startedAt, duration } ->
      if Array.any displaced simulated
      then Just { startedAt, duration, origins: world.simulated }
      else Nothing
  in
    World
      $ world
          { simulated = simulated
          , displayed = simulated
          , links = if world.environment.reduced then [] else springs connections simulated
          , interrupted = interrupted
          , maxDragDistance = Pixels 0.0
          , paintedAt = mempty
          }

-- Settle from what was on screen when the connection changed
retarget :: { previous :: World, destination :: World } -> World
retarget { previous, destination: World destination } =
  let
    move previousBody destinationBody =
      let
        nodeOffset = offsetFrom destinationBody.home.marker (marker previousBody)
        labelAdjustment =
          Spacing.fitLabel destination.environment destinationBody.home Spacing.noAdjustment
            nodeOffset
        next =
          destinationBody
            { nodeOffset = nodeOffset
            , labelAdjustment = labelAdjustment
            , relation = previousBody.relation
            }
      in
        next
          { labelShift = Labels.retargetLabelShift { previous: previousBody, destination: next } }
    simulated = Array.zipWith move (visible previous) destination.simulated
  in
    World $ destination { simulated = simulated, displayed = simulated }

marker :: NodeState -> Position
marker body = translate body.home.marker body.nodeOffset

sweep :: Ripple.Source -> Milliseconds -> Position -> Position -> NodeState -> NodeState
sweep source now from to =
  let
    encounter = Ripple.sweep source now from to
  in
    \body ->
      if body.node == Care || body.relation == Motion.Held
      then body
      else
        let
          wave = encounter (marker body) body.home.radius body.wave
        in
          if wave == body.wave then body else body { wave = wave }

hover :: World -> Milliseconds -> Position -> Position -> World
hover (World world) now from to =
  World $ world { displayed = map (sweep Ripple.Pointer now from to) world.displayed }

tickHover :: World -> Milliseconds -> World
tickHover (World world) now =
  let
    tick body =
      if Ripple.active body.wave then body { wave = Ripple.advance now body.wave } else body
  in
    World $ world { displayed = map tick world.displayed, paintedAt = now }

rippling :: World -> Boolean
rippling (World world) = Array.any (Ripple.active <<< _.wave) world.displayed

-- Apply ripples after the spring simulation so they can't change the branch motion
-- The label already moves with the dot, so subtract that motion before adding its lag
visible :: World -> Array NodeState
visible (World world) = map (applyWave world.region world.paintedAt) world.displayed

applyWave :: Contain.Region -> Milliseconds -> NodeState -> NodeState
applyWave region now body = case body.wave of
  Ripple.Ready -> body
  Ripple.Latched -> body
  Ripple.Passing start vector ->
    let
      delta = Ripple.displacement now start vector
      before = marker body
      after = confine region body (translate before delta.marker)
      nodeOffset = offsetFrom body.home.marker after
      shift = addOffsets body.labelShift (addOffsets delta.label (offsetFrom after before))
      next = body { nodeOffset = nodeOffset }
    in
      next { labelShift = Labels.confineLabel region next shift }

placements :: World -> Array Placement
placements simulation@(World world) = Spacing.placements world.paintedAt (visible simulation)

-- Follow the latest position once per frame, even when several pointer events arrive
paint :: Milliseconds -> World -> World
paint now@(Milliseconds time) simulation@(World world) = case world.pending of
  Nothing -> simulation
  Just age ->
    let
      Milliseconds last = world.paintedAt
      frames = if last == 0.0 then 1.0 else clamp 0.01 2.0 ((time - last) / (1000.0 / 60.0))
      held = map marker <<< Array.find (\b -> b.relation == Motion.Held)
      pass =
        fromMaybe identity $ sweep Ripple.Drag now <$> held world.displayed <*> held world.simulated
      display previous goal =
        let
          updated = pass
            ( if Ripple.active previous.wave
              then previous { wave = Ripple.advance now previous.wave }
              else previous
            )
          next = followGoal world.environment world.region age frames previous goal
        in
          if next.wave == updated.wave then next else next { wave = updated.wave }
      displayed = Array.zipWith display world.displayed world.simulated
    in
      World $ world { displayed = displayed, paintedAt = now, pending = Nothing }

followGoal ::
  Environment -> Contain.Region -> Milliseconds -> Number -> NodeState -> NodeState -> NodeState
followGoal environment region (Milliseconds age) frames previous goal
  | goal.relation == Motion.Independent = previous
  | goal.relation == Motion.Held =
    let
      shift = scale (pow 0.8 frames) previous.labelShift
      rest = if distance shift < Pixels 0.025 || age > 320.0 then zeroOffset else shift
    in
      goal { labelShift = Labels.confineLabel region goal rest }
  | previous.nodeOffset
    == zeroOffset
    && goal.nodeOffset
    == zeroOffset
    && previous.labelShift
    == zeroOffset
    && goal.labelShift
    == zeroOffset = goal
  | otherwise =
    let
      step = offsetFrom (marker previous) (marker goal)
      retention = if age < 36.0 then 0.58 else 0.65
      behind = limit (Pixels 10.0) (scale (pow retention frames) step)
      nodeOffset
        | distance step < Pixels 0.04 || age > 300.0 = goal.nodeOffset
        | otherwise = addOffsets goal.nodeOffset (scale (-1.0) behind)
      moved = offsetFrom (translate goal.home.marker nodeOffset) (marker previous)
      lag = limit (Pixels 4.0) (scale (0.48 / frames) moved)
      keep = pow 0.55 frames
      shift = addOffsets (scale keep previous.labelShift) (scale (1.0 - keep) lag)
      labelAdjustment = Spacing.fitLabel environment goal.home previous.labelAdjustment nodeOffset
      next = goal { nodeOffset = nodeOffset, labelAdjustment = labelAdjustment }
      labelShift
        | distance shift < Pixels 0.025 || age > 320.0 = zeroOffset
        | otherwise = Labels.confineLabel region next shift
    in
      next { labelShift = labelShift }

drag ::
  World ->
  { elapsed :: Milliseconds, pointer :: Offset, still :: Milliseconds, target :: Maybe Node } ->
  Effect World
drag simulation@(World world) { elapsed, pointer, still, target }
  | world.environment.reduced = pure $ nudge simulation pointer still
  | otherwise =
    let
      dragFrom body =
        let
          start = translate body.home.marker body.start
          point = translate start pointer
          destination = target >>= \node -> Array.find (\p -> p.node == node) world.displayed
          pulled = maybe point (\other -> Magnet.attract { target: marker other, marker: point })
            destination
        in
          offsetFrom start (confine world.region body pulled)
      pull = maybe zeroOffset dragFrom
        $ Array.find (\body -> body.relation == Motion.Held) world.simulated
      maxDragDistance = max world.maxDragDistance (distance pull)
      next = World $ world { maxDragDistance = maxDragDistance, pending = Just still }
    in
      advance next elapsed pull

-- For reduced motion and small movements during a pause, only the held dot follows the pointer
nudge :: World -> Offset -> Milliseconds -> World
nudge (World world) pointer still =
  let
    move body
      | body.relation /= Motion.Held = body
      | otherwise =
        let
          start = translate body.home.marker body.start
          point = confine world.region body (translate start pointer)
          offset = offsetFrom body.home.marker point
          adjustment = Spacing.fitLabel world.environment body.home body.labelAdjustment offset
        in
          body { nodeOffset = offset, labelAdjustment = adjustment }
    simulated = map move world.simulated
  in
    World
      $ if world.environment.reduced
        then world { simulated = simulated, displayed = simulated }
        else world { simulated = simulated, pending = Just still }

-- A paused branch has no momentum left when the pointer starts moving again
resume :: World -> World
resume (World world) =
  let
    stop body = body { velocity = stationary }
  in
    World $ world { simulated = map stop world.simulated, paintedAt = mempty }

-- Keep following the last goal without re-solving the branch
follow :: World -> Milliseconds -> World
follow (World world) still = World $ world { pending = Just still }

release :: Maybe Spacing.ConnectionPreview -> World -> World
release target simulation@(World world) =
  let
    capturePose body =
      let
        -- A preview may have shifted the destination name clear of the dragged title
        labelShift = case target of
          Just choice
            | choice.node == body.node ->
              addOffsets choice.labelOffset (scale (-1.0) body.labelAdjustment.offset)
          Just _ -> body.labelShift
          Nothing -> body.labelShift
      in
        body { wave = Ripple.Ready, velocity = stationary, labelShift = labelShift }
    simulated = map capturePose (visible simulation)
  in
    World $ world { simulated = simulated, displayed = simulated, interrupted = Nothing }

returning :: World -> Boolean
returning (World world) = isJust world.interrupted

-- Unrelated nodes keep their original return clock, even while the new drag is still
continueReturn :: Milliseconds -> World -> World
continueReturn (Milliseconds now) simulation@(World world) = case world.interrupted of
  Nothing -> simulation
  Just { startedAt: Milliseconds start, duration, origins } ->
    let
      age = Milliseconds (now - start)
      restore = settlingPose world.environment world.region { age, duration }
      advanceBody origin body
        | body.relation /= Motion.Independent = body
        | origin.nodeOffset == zeroOffset && origin.labelShift == zeroOffset = body
        | otherwise =
          let
            pose = restore origin
          in
            body
              { nodeOffset = pose.nodeOffset
              , labelShift = pose.labelShift
              , labelAdjustment = pose.labelAdjustment
              }
      interrupted = if age >= duration then Nothing else world.interrupted
    in
      World
        $ world
            { displayed = Array.zipWith advanceBody origins world.displayed
            , interrupted = interrupted
            }

settle :: World -> Settling -> World
settle (World world) settling = World
  $ world { displayed = map (settlingPose world.environment world.region settling) world.simulated }

settlingPose :: Environment -> Contain.Region -> Settling -> NodeState -> NodeState
settlingPose environment region { age: Milliseconds age, duration: Milliseconds duration } =
  let
    progress = clamp 0.0 1.0 (age / duration)
  in
    \body ->
      let
        factor = Motion.returnFactor body.relation (Motion.Progress progress)
        nodeOffset = scale factor body.nodeOffset
        labelLag = limit (Pixels 4.0) (scale (progress * (1.0 - progress) * 0.047) body.nodeOffset)
        shift = addOffsets (Labels.settlingLabelOffset environment body factor) labelLag
        labelAdjustment = Spacing.fitLabel environment body.home body.labelAdjustment nodeOffset
        next = body { nodeOffset = nodeOffset, labelAdjustment = labelAdjustment }
      in
        next { labelShift = Labels.confineLabel region next shift }

confine :: Contain.Region -> NodeState -> Position -> Position
confine region body (Position { x, y }) =
  let
    r = body.home.radius + 4.0
  in
    Position (Contain.project region 0.0 r r x y)

prepareParticle :: World -> Offset -> Milliseconds -> NodeState -> Particle
prepareParticle (World world) pull elapsed@(Milliseconds dt) body =
  let
    held = body.relation == Motion.Held
    pinned = held || body.relation == Motion.Independent
    pin coord = if pinned then notNull coord else null
    Position position =
      if held
      then confine world.region body (translate body.home.marker (addOffsets body.start pull))
      else marker body
    Velocity velocity = body.velocity
    carry
      | pinned = 0.0
      | otherwise = dt * (Motion.spring elapsed body.relation).retention
  in
    { x: position.x
    , y: position.y
    , vx: velocity.x * carry
    , vy: velocity.y * carry
    , fx: pin position.x
    , fy: pin position.y
    , body
    }

-- The label and marker share a velocity even when their combined center is off to one side
separateDescendants :: Number -> Array Particle -> Effect Unit
separateDescendants pullStrength followers = do
  let
    box particle =
      let
        home = particle.body.home
        bounds = home.footprint
        Offset offset = offsetFrom home.marker bounds.center
      in
        { x: particle.x + offset.x
        , y: particle.y + offset.y
        , vx: particle.vx
        , vy: particle.vy
        , bounds
        , particle
        }
    { padding: Pixels padding, maxPush, multiplier } = Motion.separation
    config =
      RectCollide.defaultConfig
        { halfWidth = \shape -> shape.bounds.halfWidth + padding
        , halfHeight = \shape -> shape.bounds.halfHeight + padding
        , strength = min maxPush (multiplier * pullStrength)
        }
  boxes <- map box <$> pure followers
  RectCollide.apply (RectCollide.initialize config boxes)
  for_ boxes \shape -> runEffectFn3 Node.writeVelocity shape.particle shape.vx shape.vy

applyForces :: World -> Offset -> Milliseconds -> Array Particle -> Effect Unit
applyForces simulation@(World world) pull elapsed particles = do
  -- The parent leans toward the drag while descendants follow their links
  for_ (Array.find (\p -> p.body.relation == Motion.Parent) particles) \parent -> do
    let
      settings = Motion.motionSettings world.environment.viewport
      influence = Motion.parentInfluence settings (distance pull)
      goal = translate parent.body.home.marker (scale influence pull)
      Position target = confine world.region parent.body goal
      strength = (Motion.spring elapsed Motion.Parent).strength
    Towards.apply (Towards.initialize { target: const target, strength: const strength } [ parent ])
      1.0
  unless (Array.null world.links) $ applyBranchForces simulation elapsed particles

applyBranchForces :: World -> Milliseconds -> Array Particle -> Effect Unit
applyBranchForces (World world) elapsed particles = do
  random <- Random.lcg
  let
    settings = Motion.motionSettings world.environment.viewport
    forces = Motion.branchForces settings world.maxDragDistance
    pullStrength = (Motion.spring elapsed Motion.Held).strength
    restLength { restLength: Pixels length } = length * (1.0 - forces.shortening)
    tension link = fromMaybe 0.0 do
      source <- Array.index particles link.source
      target <- Array.index particles link.target
      let
        currentLength = distance $ Offset { x: target.x - source.x, y: target.y - source.y }
      pure $ Motion.linkStrength { restLength: Pixels (restLength link), currentLength }
    linkConfig =
      Link.defaultConfig { distance = restLength, strength = Link.strengthPerLink tension }
    links = Link.initialize linkConfig random particles world.links
    followers = Array.filter (follows <<< _.body) particles
    spreading = Array.length followers > 1
  when spreading do
    let
      Pixels distanceMin = forces.distanceMin
      Pixels distanceMax = forces.distanceMax
      spread =
        ManyBody.defaultConfig
          { strength = const forces.repulsion
          , distanceMin = distanceMin
          , distanceMax = distanceMax
          }
    ManyBody.apply (ManyBody.initialize spread random followers) pullStrength
  Link.apply links pullStrength
  when spreading $ separateDescendants pullStrength followers

updateParticle :: World -> Milliseconds -> Particle -> NodeState
updateParticle (World world) (Milliseconds dt) particle
  | particle.body.relation == Motion.Independent = particle.body
  | otherwise =
    body
      { nodeOffset = nodeOffset
      , velocity = velocity
      , labelAdjustment =
          Spacing.fitLabel world.environment body.home body.labelAdjustment nodeOffset
      }
    where
    body = particle.body
    raw = { x: particle.x, y: particle.y }
    position@(Position point) = confine world.region body (Position raw)
    nodeOffset = offsetFrom body.home.marker position
    component axis impulse = if axis point /= axis raw then 0.0 else impulse / dt
    velocity = Velocity { x: component _.x particle.vx, y: component _.y particle.vy }

advance :: World -> Milliseconds -> Offset -> Effect World
advance simulation@(World world) elapsed pull = do
  let
    dt = clamp (Milliseconds 0.25) (Milliseconds 24.0) elapsed
  -- Hylograph mutates particles, so each tick needs a fresh set
  particles <- map (prepareParticle simulation pull dt) <$> pure world.simulated
  applyForces simulation pull dt particles
  Tick.integrate 1.0 particles
  pure $ World $ world { simulated = map (updateParticle simulation dt) particles }

settlingDuration :: World -> Milliseconds
settlingDuration (World world) = Motion.settlingDuration
  $ foldl (\d body -> max d (distance body.nodeOffset)) (Pixels 0.0) world.displayed
