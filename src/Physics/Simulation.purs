module Physics.Simulation
  ( World
  , Environment
  , prepare
  , grab
  , retarget
  , returning
  , hover
  , tick
  , animating
  , drag
  , release
  , startSettling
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
import Graph.Connections (Connections)
import Graph.Geometry (Distance(..), Offset(..), Position(..), Velocity(..), stationary, zeroOffset)
import Graph.Geometry as Geometry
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

type Settling =
  { startedAt :: Milliseconds
  , duration :: Milliseconds
  , origins :: Array NodeState
  , scope :: Scope
  }

data Scope = All | Unheld

type NodeState = Spacing.Body (start :: Position, velocity :: Velocity)

type Particle = Node.Node (Node.Pinnable (body :: NodeState))

newtype World =
  World
    { environment :: Environment
    , region :: Contain.Region
    , bodies :: Array NodeState
    , links :: Array (Link.Endpoints (restLength :: Distance))
    , settling :: Maybe Settling
    , paintedAt :: Milliseconds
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
    , links: []
    , settling: Nothing
    , paintedAt: mempty
    , maxDragDistance: Pixels 0.0
    }

-- Cached link indices and fresh particles must use the same branch order.
branch :: Array NodeState -> Array NodeState
branch = Array.filter (\body -> body.relation /= Motion.Independent)

grab :: Connections -> Node -> World -> World
grab connections held (World world) = do
  let
    -- Grab the dot where it appears and let the ring finish without moving it again
    grip body
      | Ripple.Passing began (Just _) <- body.wave =
        (applyWave world.region world.paintedAt body)
          { wave = Ripple.Passing began (Just zeroOffset) }
      | otherwise = body
    bodies = world.bodies <#> \original -> do
      let
        relation = Motion.relation connections held original.node
        body = if relation == Motion.Held then grip original else original
      body { start = marker body, velocity = stationary, relation = relation }
    displaced body = body.relation == Motion.Independent && not (atHome body)
    settling =
      if Array.any displaced bodies then map (_ { scope = Unheld }) world.settling else Nothing
    moving = branch bodies
    spring target child = do
      parent <- Motion.following child.relation
      source <- Array.findIndex (\other -> other.node == parent) moving
      origin <- Array.index moving source
      pure
        { source
        , target
        , restLength: Geometry.distanceBetween origin.home.marker child.home.marker
        }
    links =
      if world.environment.reduced then [] else Array.catMaybes (Array.mapWithIndex spring moving)
  World
    $ world { bodies = bodies, links = links, settling = settling, maxDragDistance = Pixels 0.0 }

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
      offset = Geometry.offsetFrom target.home.marker (marker source)
      next = fit destination.environment (target { relation = source.relation }) offset

marker :: NodeState -> Position
marker body = Geometry.translate body.home.marker body.nodeOffset

fit :: Environment -> NodeState -> Offset -> NodeState
fit environment body nodeOffset =
  body
    { nodeOffset = nodeOffset
    , labelAdjustment = Spacing.fitLabel environment body.home body.labelAdjustment nodeOffset
    }

atHome :: NodeState -> Boolean
atHome body = body.nodeOffset == zeroOffset && body.labelShift == zeroOffset

sweep :: Ripple.Source -> Milliseconds -> Position -> Position -> NodeState -> NodeState
sweep source now from to = respond
  where
  encounter = Ripple.sweep source now from to
  respond body
    | body.node == Care || body.relation == Motion.Held = body
    | otherwise = if wave == body.wave then body else body { wave = wave }
      where
      wave = encounter (marker body) body.home.radius body.wave

hover :: World -> Milliseconds -> Position -> Position -> World
hover (World world) now from to = do
  let
    pass = sweep Ripple.Pointer now from to
    approach = sweep Ripple.ProjectPointer now from to
    respond body = if isProject body.node then approach body else pass body
  World $ world { bodies = map respond world.bodies }

animating :: World -> Boolean
animating (World world) = isJust world.settling || Array.any active world.bodies
  where
  active body = Ripple.active body.wave || body.labelShift /= zeroOffset

-- Keep ripples out of the springs and count the dot's motion only once
visible :: World -> Array NodeState
visible (World world) = map (applyWave world.region world.paintedAt) world.bodies

applyWave :: Contain.Region -> Milliseconds -> NodeState -> NodeState
applyWave region now body
  | Ripple.Passing start (Just vector) <- body.wave = do
    let
      delta = Ripple.displacement now start vector
      before = marker body
      after = confine region body (Geometry.translate before delta.marker)
      nodeOffset = Geometry.offsetFrom body.home.marker after
      shift = Geometry.addOffsets body.labelShift
        (Geometry.addOffsets delta.label (Geometry.offsetFrom after before))
      next = body { nodeOffset = nodeOffset }
    next { labelShift = Labels.confineLabel region next shift }
  | otherwise = body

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
        raw = Geometry.translate held.start pointer
        pullTo goal = Magnet.attract { target: goal, marker: raw }
        point = confine world.region held (if reduced then raw else maybe raw pullTo destination)
        pull = Geometry.offsetFrom held.start point
        pass = sweep Ripple.Drag now (marker held) point
        advance body
          | body.relation == Motion.Held = fit world.environment (Ripple.advance now body)
            (Geometry.offsetFrom body.home.marker point)
          | reduced = body
          | otherwise = pass (Ripple.advance now body)
        Milliseconds time = now
        Milliseconds previous = world.paintedAt
        frame = clamp 0.25 24.0 (time - previous)
        stop body
          | body.relation == Motion.Independent = body
          | otherwise = body { labelShift = easeLabel frame body zeroOffset, velocity = stationary }
        bodies = map advance world.bodies
        travel = max world.maxDragDistance (Geometry.distance pull)
        next = world { maxDragDistance = travel, paintedAt = now }
      case if reduced then Nothing else elapsed of
        Nothing -> pure $ World $ next { bodies = map stop bodies }
        Just duration -> do
          let
            dt = clamp (Milliseconds 0.25) (Milliseconds 24.0) duration
          -- Hylograph mutates particles, so allocate them each time the effect runs.
          particles <- map (prepareParticle dt) <$> pure (branch bodies)
          applyForces (World next) pull dt particles
          Tick.integrate 1.0 particles
          let
            update particle = Tuple particle.body.index (updateParticle (World next) dt particle)
          pure $ World $ next { bodies = Array.updateAtIndices (map update particles) bodies }

release :: Maybe Spacing.ConnectionPreview -> World -> World
release target simulation@(World world) =
  World $ world { bodies = map capture (visible simulation), settling = Nothing }
  where
  capture body = body { wave = Ripple.Ready, velocity = stationary, labelShift = shift }
    where
    -- A preview may have moved the destination name clear of the dragged title.
    shift
      | Just choice <- target, choice.node == body.node =
        Geometry.addOffsets choice.labelOffset (Geometry.scale (-1.0) body.labelAdjustment.offset)
      | otherwise = body.labelShift

returning :: World -> Boolean
returning (World world) = isJust world.settling

startSettling :: Milliseconds -> World -> World
startSettling startedAt (World world) =
  World $ world { settling = Just { startedAt, duration, origins: world.bodies, scope: All } }
  where
  travel = foldl (\d body -> max d (Geometry.distance body.nodeOffset)) (Pixels 0.0) world.bodies
  duration = Motion.settlingDuration travel

-- A new grab takes over its branch while the rest finish on the original clock.
tick :: Milliseconds -> World -> World
tick now@(Milliseconds time) (World world) = case world.settling of
  Nothing -> World $ world { bodies = map (Ripple.advance now) world.bodies, paintedAt = now }
  Just { startedAt: Milliseconds start, duration: Milliseconds duration, origins, scope } ->
    World $ world { bodies = bodies, settling = if progress < 1.0 then world.settling else Nothing }
    where
    progress = clamp 0.0 1.0 ((time - start) / duration)
    restore = settlingPose world.environment world.region progress
    bodies = case scope of
      Unheld -> Array.zipWith resume origins world.bodies
      All -> map restore origins
    resume origin body
      | body.relation /= Motion.Independent || atHome origin = body
      | otherwise = (restore origin) { relation = Motion.Independent, wave = body.wave }

settlingPose :: Environment -> Contain.Region -> Progress -> NodeState -> NodeState
settlingPose environment region progress body = do
  let
    factor = Motion.returnFactor body.relation progress
    nodeOffset = Geometry.scale factor body.nodeOffset
    labelLag = Geometry.limit (Pixels 4.0)
      (Geometry.scale (progress * (1.0 - progress) * 0.047) body.nodeOffset)
    shift = Geometry.addOffsets (Labels.settlingLabelOffset environment body factor) labelLag
    next = fit environment body nodeOffset
  next { labelShift = Labels.confineLabel region next shift }

confine :: Contain.Region -> NodeState -> Position -> Position
confine region body (Position { x, y }) = Position (Contain.project region 0.0 r r x y)
  where
  r = body.home.radius + 4.0

prepareParticle :: Milliseconds -> NodeState -> Particle
prepareParticle elapsed@(Milliseconds dt) body = do
  let
    held = body.relation == Motion.Held
    pin coord = if held then notNull coord else null
    Position { x, y } = marker body
    Velocity velocity = body.velocity
    carry = if held then 0.0 else dt * (Motion.spring elapsed body.relation).retention
  { x, y, vx: velocity.x * carry, vy: velocity.y * carry, fx: pin x, fy: pin y, body }

-- The label and marker share a velocity even when their combined center is off to one side
separateDescendants :: Number -> Array Particle -> Effect Unit
separateDescendants pullStrength followers = do
  let
    box particle@{ body, vx, vy } = { x: point.x, y: point.y, vx, vy, bounds, particle }
      where
      bounds = body.home.footprint
      Position point = Geometry.translate bounds.center body.nodeOffset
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
      influence = Motion.parentInfluence viewport (Geometry.distance pull)
      goal = Geometry.translate parent.body.home.marker (Geometry.scale influence pull)
      Position target = confine world.region parent.body goal
      strength = (Motion.spring elapsed Motion.Parent).strength
    Towards.apply (Towards.initialize { target: const target, strength: const strength } [ parent ])
      1.0
  unless (Array.null world.links) do
    random <- Random.lcg
    let
      followers = Array.mapMaybe (\link -> Array.index particles link.target) world.links
      spreading = Array.length followers > 1
      { shortening, spread } = Motion.branchForces viewport world.maxDragDistance
      strength = (Motion.spring elapsed Motion.Held).strength
      rest { restLength: Pixels length } = length * (1.0 - shortening)
      tension link = fromMaybe 0.0 do
        origin <- Array.index particles link.source
        child <- Array.index particles link.target
        pure $ Motion.linkStrength (Pixels (rest link))
          (Geometry.distanceBetween (marker origin.body) (marker child.body))
      config = Link.defaultConfig { distance = rest, strength = Link.strengthPerLink tension }
    when spreading $ ManyBody.apply (ManyBody.initialize spread random followers) strength
    Link.apply (Link.initialize config random particles world.links) strength
    when spreading $ separateDescendants strength followers

-- Regrabbing a label mid-return can leave it on the opposite side of its marker.
easeLabel :: Number -> NodeState -> Offset -> Offset
easeLabel dt body target@(Offset goal)
  | target == zeroOffset && Geometry.distance body.labelShift < Pixels 0.25 = zeroOffset
  | otherwise = Offset $ lerpPoint goal prior (pow retention (dt / (1000.0 / 60.0)))
    where
    Offset prior = body.labelShift
    retention = if body.relation == Motion.Held then 0.8 else 0.5

updateParticle :: World -> Milliseconds -> Particle -> NodeState
updateParticle (World world) (Milliseconds dt) particle@{ body } = do
  let
    raw = { x: particle.x, y: particle.y }
    position@(Position point) = confine world.region body (Position raw)
    offset = Geometry.offsetFrom body.home.marker position
    component axis impulse = if axis point /= axis raw then 0.0 else impulse / dt
    velocity = Velocity { x: component _.x particle.vx, y: component _.y particle.vy }
    next = fit world.environment body offset
    lag = Geometry.scale (-12.0 / dt) (Geometry.offsetFrom (marker body) position)
    shift = easeLabel dt body (Geometry.limit (Pixels 4.0) lag)
  next { velocity = velocity, labelShift = Labels.confineLabel world.region next shift }
