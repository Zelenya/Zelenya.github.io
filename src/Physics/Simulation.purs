module Physics.Simulation
  ( World
  , Environment
  , Settling
  , prepare
  , grab
  , retarget
  , continueReturn
  , returning
  , hover
  , tickHover
  , animating
  , drag
  , release
  , startSettling
  , settle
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
import Data.Tuple (Tuple(..))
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
  , distanceBetween
  , limit
  , scale
  , offsetFrom
  , stationary
  , translate
  , zeroOffset
  )
import Graph.Layout (Measured, Viewport)
import Graph.Model (findNode, isProject, Node(..))
import Hylograph.Forces.Contain as Contain
import Hylograph.Forces.Link as Link
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Forces.Node as Node
import Hylograph.Forces.Random as Random
import Hylograph.Forces.RectCollide as RectCollide
import Hylograph.Forces.Tick as Tick
import Hylograph.Forces.Towards as Towards
import Hylograph.Transition.Interpolate (lerpPoint)
import Hylograph.Transition.Tick (Progress)
import Physics.Labels as Labels
import Physics.Magnet as Magnet
import Physics.Motion as Motion
import Physics.Ripple as Ripple
import Physics.Spacing (Located)
import Physics.Spacing as Spacing

type Environment =
  { width :: Number, height :: Number, gutter :: Number, viewport :: Viewport, reduced :: Boolean }

newtype Settling =
  Settling { startedAt :: Milliseconds, duration :: Milliseconds, origins :: Array NodeState }

type NodeState = Spacing.Body (start :: Position, velocity :: Velocity)

type Spring = Link.Endpoints (restLength :: Distance)

type Particle = Node.Node (Node.Pinnable (body :: NodeState))

newtype World =
  World
    { environment :: Environment
    , region :: Contain.Region
    , bodies :: Array NodeState
    , interrupted :: Maybe Settling
    , paintedAt :: Milliseconds
    , links :: Array Spring
    , maxDragDistance :: Distance
    }

prepare :: Environment -> Array Measured -> World
prepare environment measured = do
  let
    canvasPadding = 4.0
    region = Contain.rectangle canvasPadding canvasPadding (environment.width - canvasPadding)
      (environment.height - canvasPadding)
    body index { node, bounds } =
      { index
      , node
      , home: bounds
      , labelAdjustment: Spacing.noAdjustment
      , labelShift: zeroOffset
      , wave: Ripple.Ready
      , relation: Motion.Independent
      , start: bounds.marker
      , nodeOffset: zeroOffset
      , velocity: stationary
      }
  World
    { environment
    , region
    , bodies: Array.mapWithIndex body measured
    , interrupted: Nothing
    , paintedAt: mempty
    , links: []
    , maxDragDistance: Pixels 0.0
    }

-- Keep link indices local to the moving branch. The original indices restore paint order.
branch :: Array NodeState -> Array NodeState
branch = Array.filter (\body -> body.relation /= Motion.Independent)

springs :: Connections -> Array NodeState -> Array Spring
springs connections bodies = Array.catMaybes (Array.mapWithIndex connect bodies)
  where
  connect childIndex child
    | not (Motion.isDescendant child.relation) = Nothing
    | otherwise = do
      parent <- parentOf connections child.node
      source <- Array.findIndex (\body -> body.node == parent) bodies
      parentBody <- Array.index bodies source
      let
        restLength = distanceBetween parentBody.home.marker child.home.marker
      pure { source, target: childIndex, restLength }

grab :: Connections -> Node -> Maybe Settling -> World -> World
grab connections held settling (World world) = do
  let
    -- Grab the dot where it appears and let the ring finish without moving it again
    grip body = case body.wave of
      Ripple.Passing began (Just _) ->
        (applyWave world.region world.paintedAt body)
          { wave = Ripple.Passing began (Just zeroOffset) }
      Ripple.Passing _ Nothing -> body
      Ripple.Ready -> body
      Ripple.Latched -> body
    bodies = world.bodies <#> \original -> do
      let
        relation = Motion.relation connections held original.node
        body = if relation == Motion.Held then grip original else original
      body { start = marker body, velocity = stationary, relation = relation }
    displaced body = body.relation == Motion.Independent && not (atHome body)
    interrupted = if Array.any displaced bodies then settling else Nothing
  World
    $ world
        { bodies = bodies
        , links = if world.environment.reduced then [] else springs connections (branch bodies)
        , interrupted = interrupted
        , maxDragDistance = Pixels 0.0
        }

-- A marker with its own animation already owns the trip to its destination
retarget :: { previous :: World, destination :: World, fixed :: Maybe Node } -> World
retarget { previous, destination: World destination, fixed } =
  World $ destination { bodies = bodies }
  where
  bodies = Array.zipWith move (visible previous) destination.bodies
  move source target
    | fixed == Just target.node = target
    | otherwise =
      next { labelShift = Labels.retargetLabelShift { previous: source, destination: next } }
      where
      offset = offsetFrom target.home.marker (marker source)
      next = fit destination.environment (target { relation = source.relation }) offset

marker :: NodeState -> Position
marker body = translate body.home.marker body.nodeOffset

fit :: Environment -> NodeState -> Offset -> NodeState
fit environment body nodeOffset =
  body
    { nodeOffset = nodeOffset
    , labelAdjustment = Spacing.fitLabel environment body.home body.labelAdjustment nodeOffset
    }

atHome :: NodeState -> Boolean
atHome body = body.nodeOffset == zeroOffset && body.labelShift == zeroOffset

sweep :: Ripple.Source -> Milliseconds -> Position -> Position -> NodeState -> NodeState
sweep source now from to = do
  let
    encounter = Ripple.sweep source now from to
  \body ->
    if body.node == Care || body.relation == Motion.Held
    then body
    else do
      let
        wave = encounter (marker body) body.home.radius body.wave
      if wave == body.wave then body else body { wave = wave }

hover :: World -> Milliseconds -> Position -> Position -> World
hover (World world) now from to = do
  let
    pass = sweep Ripple.Pointer now from to
    approach = sweep Ripple.ProjectPointer now from to
    respond body = if isProject body.node then approach body else pass body
  World $ world { bodies = map respond world.bodies }

advanceWave :: Milliseconds -> NodeState -> NodeState
advanceWave now body
  | Ripple.active body.wave = body { wave = Ripple.advance now body.wave }
  | otherwise = body

tickHover :: World -> Milliseconds -> World
tickHover (World world) now =
  World $ world { bodies = map (advanceWave now) world.bodies, paintedAt = now }

animating :: World -> Boolean
animating (World world) = isJust world.interrupted || Array.any active world.bodies
  where
  active body = Ripple.active body.wave || body.labelShift /= zeroOffset

-- Keep ripples out of the springs and count the dot's motion only once
visible :: World -> Array NodeState
visible (World world) = map (applyWave world.region world.paintedAt) world.bodies

applyWave :: Contain.Region -> Milliseconds -> NodeState -> NodeState
applyWave region now body = case body.wave of
  Ripple.Ready -> body
  Ripple.Latched -> body
  Ripple.Passing _ Nothing -> body
  Ripple.Passing start (Just vector) -> do
    let
      delta = Ripple.displacement now start vector
      before = marker body
      after = confine region body (translate before delta.marker)
      nodeOffset = offsetFrom body.home.marker after
      shift = addOffsets body.labelShift (addOffsets delta.label (offsetFrom after before))
      next = body { nodeOffset = nodeOffset }
    next { labelShift = Labels.confineLabel region next shift }

placements :: World -> Array Located
placements simulation@(World world) = Spacing.placements world.paintedAt (visible simulation)

drag ::
  World ->
  { now :: Milliseconds, elapsed :: Maybe Milliseconds, pointer :: Offset, target :: Maybe Node } ->
  Effect World
drag simulation@(World world) { now, elapsed, pointer, target } =
  case Array.find (\body -> body.relation == Motion.Held) world.bodies of
    Nothing -> pure simulation
    Just held -> do
      let
        reduced = world.environment.reduced
        destination = target >>= \node -> marker <$> findNode world.bodies node
        raw = translate held.start pointer
        pullTo goal = Magnet.attract { target: goal, marker: raw }
        point = confine world.region held (if reduced then raw else maybe raw pullTo destination)
        pull = offsetFrom held.start point
        pass = sweep Ripple.Drag now (marker held) point
        advance body
          | body.relation == Motion.Held =
            fit world.environment (advanceWave now body) (offsetFrom body.home.marker point)
          | reduced = body
          | otherwise = pass (advanceWave now body)
        Milliseconds time = now
        Milliseconds previous = world.paintedAt
        frame = clamp 0.25 24.0 (time - previous)
        stop body
          | body.relation == Motion.Independent = body
          | otherwise = body { labelShift = easeLabel frame body zeroOffset, velocity = stationary }
        bodies = map advance world.bodies
        next =
          world { maxDragDistance = max world.maxDragDistance (distance pull), paintedAt = now }
      case if reduced then Nothing else elapsed of
        Nothing -> pure $ World $ next { bodies = map stop bodies }
        Just duration -> do
          let
            dt = clamp (Milliseconds 0.25) (Milliseconds 24.0) duration
          -- Hylograph mutates particles, so each tick needs a fresh set.
          particles <- map (prepareParticle dt) <$> pure (branch bodies)
          applyForces (World next) pull dt particles
          Tick.integrate 1.0 particles
          let
            update particle = Tuple particle.body.index (updateParticle (World next) dt particle)
          pure $ World $ next { bodies = Array.updateAtIndices (map update particles) bodies }

release :: Maybe Spacing.ConnectionPreview -> World -> World
release target simulation@(World world) = do
  let
    capturePose body = do
      let
        -- A preview may have shifted the destination name clear of the dragged title
        labelShift = case target of
          Just choice
            | choice.node == body.node ->
              addOffsets choice.labelOffset (scale (-1.0) body.labelAdjustment.offset)
          Just _ -> body.labelShift
          Nothing -> body.labelShift
      body { wave = Ripple.Ready, velocity = stationary, labelShift = labelShift }
  World $ world { bodies = map capturePose (visible simulation), interrupted = Nothing }

returning :: World -> Boolean
returning (World world) = isJust world.interrupted

-- Other branches keep settling even if the new drag pauses
continueReturn :: Milliseconds -> World -> World
continueReturn now simulation@(World world) = case world.interrupted of
  Nothing -> simulation
  Just clock@(Settling { origins }) -> do
    let
      progress = progressAt now clock
      restore = settlingPose world.environment world.region progress
      advanceBody origin body
        | body.relation /= Motion.Independent || atHome origin = body
        | otherwise = (restore origin) { relation = Motion.Independent, wave = body.wave }
      interrupted = if progress >= 1.0 then Nothing else world.interrupted
    World
      $ world { bodies = Array.zipWith advanceBody origins world.bodies, interrupted = interrupted }

startSettling :: Milliseconds -> World -> Settling
startSettling startedAt (World world) = do
  let
    travel = foldl (\d body -> max d (distance body.nodeOffset)) (Pixels 0.0) world.bodies
  Settling { startedAt, duration: Motion.settlingDuration travel, origins: world.bodies }

progressAt :: Milliseconds -> Settling -> Progress
progressAt (Milliseconds now)
  (Settling { startedAt: Milliseconds start, duration: Milliseconds duration }) =
  clamp 0.0 1.0 ((now - start) / duration)

settle :: Milliseconds -> Settling -> World -> Maybe World
settle now clock@(Settling { origins }) (World world) = do
  let
    progress = progressAt now clock
    restore = settlingPose world.environment world.region progress
  if progress >= 1.0 then Nothing else Just $ World $ world { bodies = map restore origins }

settlingPose :: Environment -> Contain.Region -> Progress -> NodeState -> NodeState
settlingPose environment region progress body = do
  let
    factor = Motion.returnFactor body.relation progress
    nodeOffset = scale factor body.nodeOffset
    labelLag = limit (Pixels 4.0) (scale (progress * (1.0 - progress) * 0.047) body.nodeOffset)
    shift = addOffsets (Labels.settlingLabelOffset environment body factor) labelLag
    next = fit environment body nodeOffset
  next { labelShift = Labels.confineLabel region next shift }

confine :: Contain.Region -> NodeState -> Position -> Position
confine region body (Position { x, y }) = do
  let
    r = body.home.radius + 4.0
  Position (Contain.project region 0.0 r r x y)

prepareParticle :: Milliseconds -> NodeState -> Particle
prepareParticle elapsed@(Milliseconds dt) body = do
  let
    held = body.relation == Motion.Held
    pin coord = if held then notNull coord else null
    Position position = marker body
    Velocity velocity = body.velocity
    carry = if held then 0.0 else dt * (Motion.spring elapsed body.relation).retention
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
    box particle = do
      let
        home = particle.body.home
        bounds = home.footprint
        Offset offset = offsetFrom home.marker bounds.center
        x = particle.x + offset.x
        y = particle.y + offset.y
      { x, y, vx: particle.vx, vy: particle.vy, bounds, particle }
    padding = 8.0
    config =
      RectCollide.defaultConfig
        { halfWidth = \shape -> shape.bounds.halfWidth + padding
        , halfHeight = \shape -> shape.bounds.halfHeight + padding
        , strength = min 0.45 (3.4 * pullStrength)
        }
  boxes <- map box <$> pure followers
  RectCollide.apply (RectCollide.initialize config boxes)
  for_ boxes \shape -> runEffectFn3 Node.writeVelocity shape.particle shape.vx shape.vy

applyForces :: World -> Offset -> Milliseconds -> Array Particle -> Effect Unit
applyForces (World world) pull elapsed particles = do
  let
    viewport = world.environment.viewport
  -- The parent leans toward the drag while descendants follow their links
  for_ (Array.find (\p -> p.body.relation == Motion.Parent) particles) \parent -> do
    let
      influence = Motion.parentInfluence viewport (distance pull)
      goal = translate parent.body.home.marker (scale influence pull)
      Position target = confine world.region parent.body goal
      strength = (Motion.spring elapsed Motion.Parent).strength
    Towards.apply (Towards.initialize { target: const target, strength: const strength } [ parent ])
      1.0
  unless (Array.null world.links) do
    random <- Random.lcg
    let
      { shortening, spread } = Motion.branchForces viewport world.maxDragDistance
      strength = (Motion.spring elapsed Motion.Held).strength
      restLength { restLength: Pixels length } = length * (1.0 - shortening)
      tension link = fromMaybe 0.0 do
        source <- Array.index particles link.source
        target <- Array.index particles link.target
        let
          currentLength = distance $ Offset { x: target.x - source.x, y: target.y - source.y }
        pure $ Motion.linkStrength { restLength: Pixels (restLength link), currentLength }
      links = Link.defaultConfig { distance = restLength, strength = Link.strengthPerLink tension }
      followers = Array.filter (Motion.isDescendant <<< _.body.relation) particles
      spreading = Array.length followers > 1
    when spreading $ ManyBody.apply (ManyBody.initialize spread random followers) strength
    Link.apply (Link.initialize links random particles world.links) strength
    when spreading $ separateDescendants strength followers

-- Regrabbing a label mid-return can leave it on the opposite side of its marker.
easeLabel :: Number -> NodeState -> Offset -> Offset
easeLabel dt body target@(Offset goal)
  | target == zeroOffset && distance body.labelShift < Pixels 0.25 = zeroOffset
  | otherwise = Offset $ lerpPoint goal prior (pow retention (dt / (1000.0 / 60.0)))
    where
    Offset prior = body.labelShift
    retention = if body.relation == Motion.Held then 0.8 else 0.5

updateParticle :: World -> Milliseconds -> Particle -> NodeState
updateParticle (World world) (Milliseconds dt) particle@{ body } = do
  let
    raw = { x: particle.x, y: particle.y }
    position@(Position point) = confine world.region body (Position raw)
    offset = offsetFrom body.home.marker position
    component axis impulse = if axis point /= axis raw then 0.0 else impulse / dt
    velocity = Velocity { x: component _.x particle.vx, y: component _.y particle.vy }
    next = fit world.environment body offset
    lag = scale (-12.0 / dt) (offsetFrom (marker body) position)
    shift = easeLabel dt body (limit (Pixels 4.0) lag)
  next { velocity = velocity, labelShift = Labels.confineLabel world.region next shift }
