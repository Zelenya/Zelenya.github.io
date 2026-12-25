module Physics.Simulation
  ( World
  , Environment
  , prepare
  , grab
  , hold
  , hasDriftingNodes
  , needsHoldFrame
  , drag
  , release
  , settlingDuration
  , settle
  , placements
  )
  where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl, for_)
import Data.Int (ceil, toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (null, notNull)
import Data.Number (exp)
import Data.Time.Duration (Milliseconds(..))
import Effect (Effect)
import Effect.Uncurried (runEffectFn3)
import Graph.Geometry
  ( Distance(..)
  , Offset(..)
  , Position(..)
  , Velocity(..)
  , distance
  , offsetFrom
  , speed
  , stationary
  , translate
  , zeroOffset
  )
import Graph.Layout (Viewport)
import Graph.Model (Node(..), describe)
import Hylograph.Forces.Contain as Contain
import Hylograph.Forces.Link as Link
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Forces.Node as Node
import Hylograph.Forces.Random as Random
import Hylograph.Forces.RectCollide as RectCollide
import Hylograph.Forces.Tick as Tick
import Hylograph.Forces.Towards as Towards
import Physics.Motion as Motion
import Physics.Spacing (NodeBounds, Placement)
import Physics.Spacing as Spacing

type Environment =
  { width :: Number, height :: Number, gutter :: Number, viewport :: Viewport, reduced :: Boolean }

type NodeState =
  { node :: Node
  , home :: NodeBounds
  , labelAdjustment :: Spacing.LabelAdjustment
  , relation :: Motion.Relation
  , start :: Offset
  , nodeOffset :: Offset
  , velocity :: Velocity
  }

type Spring = Link.Endpoints (restLength :: Distance)

type Particle = Node.Node
  (Node.Pinnable (body :: NodeState, goal :: Position, strength :: Number))

newtype World =
  World
    { environment :: Environment
    , region :: Contain.Region
    , particles :: Array NodeState
    , links :: Array Spring
    , releaseVelocity :: Velocity
    , maxDragDistance :: Distance
    }

prepare :: Environment -> Array { node :: Node, bounds :: NodeBounds } -> World
prepare environment measured =
  let
    canvasPadding = 4.0
    region = Contain.rectangle canvasPadding canvasPadding (environment.width - canvasPadding)
      (environment.height - canvasPadding)
    body { node, bounds } =
      { node
      , home: bounds
      , labelAdjustment: Spacing.noAdjustment
      , relation: Motion.Independent
      , start: zeroOffset
      , nodeOffset: zeroOffset
      , velocity: stationary
      }
  in
    World
      { environment
      , region
      , particles: map body measured
      , links: []
      , releaseVelocity: stationary
      , maxDragDistance: Pixels 0.0
      }

follows :: NodeState -> Boolean
follows = Motion.isDescendant <<< _.relation

springs :: Array NodeState -> Array Spring
springs particles = Array.catMaybes (Array.mapWithIndex connect particles)
  where
  connect childIndex child
    | not (follows child) = Nothing
    | otherwise = do
      parent <- (describe child.node).mainParent
      source <- Array.findIndex (\body -> body.node == parent) particles
      pivot <- Array.index particles source
      let
        restLength = distance (offsetFrom pivot.home.marker child.home.marker)
      pure { source, target: childIndex, restLength }

grab :: Node -> World -> World
grab held (World world) =
  let
    particles = world.particles <#> \body ->
      let
        relation = Motion.relation held body.node
        velocity = if relation == Motion.Independent then body.velocity else stationary
      in
        body { start = body.nodeOffset, velocity = velocity, relation = relation }
  in
    World $ world { particles = particles, links = springs particles, maxDragDistance = Pixels 0.0 }

placements :: World -> Array Placement
placements (World world) = Spacing.placements world.particles

data Step
  = Holding
  | Pulling Offset
  | Returning { age :: Milliseconds, progress :: Motion.Progress }

isHolding :: Step -> Boolean
isHolding = case _ of
  Holding -> true
  Pulling _ -> false
  Returning _ -> false

isPulling :: Step -> Boolean
isPulling = case _ of
  Holding -> false
  Pulling _ -> true
  Returning _ -> false

dragTarget :: Environment -> Offset -> NodeState -> Offset
dragTarget environment pointer@(Offset delta) =
  let
    influence = Motion.parentInfluence (Motion.motionSettings environment.viewport) (distance pointer)
  in
    \body -> case body.relation of
      Motion.Held ->
        let
          Offset start = body.start
        in
          Offset { x: start.x + delta.x, y: start.y + delta.y }
      -- A parent caught mid-return still belongs near home
      Motion.Parent ->
        if environment.reduced
        then body.nodeOffset
        else Offset { x: influence * delta.x, y: influence * delta.y }
      Motion.Descendant _ -> body.nodeOffset
      Motion.Independent -> zeroOffset

hasDriftingNodes :: World -> Boolean
hasDriftingNodes (World world) =
  Array.any (\body -> body.relation == Motion.Independent && body.nodeOffset /= zeroOffset)
    world.particles

needsHoldFrame :: World -> Boolean
needsHoldFrame simulation@(World world) = hasDriftingNodes simulation
  || Array.any (\body -> body.relation == Motion.Parent && body.nodeOffset /= zeroOffset)
    world.particles

hold :: World -> Milliseconds -> Effect World
hold world elapsed = advance world elapsed Holding

drag :: World -> { elapsed :: Milliseconds, pointer :: Offset } -> Effect World
drag (World world) { elapsed, pointer } =
  let
    dragFrom body =
      let
        start = translate body.home.marker body.start
        held = confine world.region body (translate start pointer)
      in
        offsetFrom start held
    pull = case Array.find (\body -> body.relation == Motion.Held) world.particles of
      Just held -> dragFrom held
      Nothing -> zeroOffset
    maxDragDistance = max world.maxDragDistance (distance pull)
  in
    advance (World $ world { maxDragDistance = maxDragDistance }) elapsed (Pulling pull)

-- Return from the actual swing position, including mid-reversal
release :: World -> World
release (World world) =
  let
    releaseVelocity = case Array.find (\body -> body.relation == Motion.Held) world.particles of
      Nothing -> stationary
      Just body -> if Array.null world.links then stationary else body.velocity
    particles = world.particles <#> \body -> body { start = body.nodeOffset }
  in
    World $ world { particles = particles, releaseVelocity = releaseVelocity }

maxStep :: Milliseconds
maxStep = Milliseconds 24.0

-- Sample the return curve between slow frames so the springs keep up with wall time
settle ::
  World ->
  { age :: Milliseconds, elapsed :: Milliseconds, duration :: Milliseconds } ->
  Effect World
settle world
  { age: Milliseconds age, elapsed: Milliseconds elapsed, duration: Milliseconds duration } =
  go world (steps - 1)
  where
  maxSubsteps = 6
  Milliseconds limit = maxStep
  steps = clamp 1 maxSubsteps (ceil $ elapsed / limit)
  dt = elapsed / toNumber steps
  go pose left = do
    let
      time = age - toNumber left * dt
      progress = Motion.Progress $ time / duration
    next <- advance pose (Milliseconds dt) (Returning { age: Milliseconds time, progress })
    if left == 0 then pure next else go next (left - 1)

confine :: Contain.Region -> NodeState -> Position -> Position
confine region body (Position { x, y }) =
  let
    r = body.home.radius + 4.0
  in
    Position (Contain.project region 0.0 r r x y)

targetOffset :: World -> Step -> NodeState -> Offset
targetOffset (World world) = case _ of
  Holding -> \body -> if body.relation == Motion.Parent then zeroOffset else body.nodeOffset
  Pulling pull -> dragTarget world.environment pull
  Returning { age, progress } -> \body ->
    let
      factor = Motion.returnFactor body.relation progress
      Offset start = body.start
      Offset coast =
        if body.relation == Motion.Held
        then Motion.glide age world.releaseVelocity
        else zeroOffset
    in
      Offset { x: (start.x + coast.x) * factor, y: (start.y + coast.y) * factor }

prepareParticle :: World -> Step -> Milliseconds -> NodeState -> Particle
prepareParticle simulation@(World world) step elapsed@(Milliseconds dt) =
  let
    target = targetOffset simulation step
    holding = isHolding step
    pulling = isPulling step
  in
    \body ->
      let
        offset = if body.relation == Motion.Independent then zeroOffset else target body
        goal = confine world.region body (translate body.home.marker offset)
        Velocity velocity = body.velocity
        pinned = body.node == Care || body.relation == Motion.Held || (holding && follows body)
        pin coord = if pinned then notNull coord else null
        Position position = if pinned then goal else translate body.home.marker body.nodeOffset
        spring = Motion.spring elapsed body.relation
        carry = if pinned || world.environment.reduced then 0.0 else dt * spring.retention
      in
        { x: position.x
        , y: position.y
        , vx: velocity.x * carry
        , vy: velocity.y * carry
        , fx: pin position.x
        , fy: pin position.y
        , body
        , goal
        , strength: if pulling && follows body then 0.0 else spring.strength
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

applyForces :: World -> Step -> Milliseconds -> Array Particle -> Effect Unit
applyForces (World world) step elapsed particles = do
  let
    goal { goal: Position point } = point
  Towards.apply (Towards.initialize { target: goal, strength: _.strength } particles) 1.0
  random <- Random.lcg
  let
    settings = Motion.motionSettings world.environment.viewport
    forces = Motion.branchForces settings world.maxDragDistance
    pullStrength = (Motion.spring elapsed Motion.Held).strength
    pulling = isPulling step
    linkScale = case step of
      Holding -> Motion.relaxedLinkScale
      Pulling _ -> 1.0
      Returning { progress } -> Motion.returnLinkScale progress
    restLength { restLength: Pixels length } =
      if pulling then length * (1.0 - forces.shortening) else length
    tension link = fromMaybe 0.0 do
      source <- Array.index particles link.source
      target <- Array.index particles link.target
      let
        currentLength = distance $ Offset { x: target.x - source.x, y: target.y - source.y }
      pure $ Motion.linkStrength { restLength: Pixels (restLength link), currentLength }
    linkConfig = Link.defaultConfig
      { distance = restLength
      , strength = if pulling then Link.strengthPerLink tension else Link.defaultConfig.strength
      }
    links = Link.initialize linkConfig random particles world.links
    followers = Array.filter (follows <<< _.body) particles
    spreading = pulling && Array.length followers > 1
  when spreading do
    let
      Pixels distanceMin = forces.distanceMin
      Pixels distanceMax = forces.distanceMax
      spread = ManyBody.defaultConfig
        { strength = const forces.repulsion, distanceMin = distanceMin, distanceMax = distanceMax }
    ManyBody.apply (ManyBody.initialize spread random followers) pullStrength
  Link.apply links (linkScale * pullStrength)
  when spreading $ separateDescendants pullStrength followers

updateParticle :: World -> Step -> Milliseconds -> Particle -> NodeState
updateParticle (World world) step (Milliseconds dt) particle =
  let
    body = particle.body
    raw = { x: particle.x, y: particle.y }
    position@(Position point) = confine world.region body (Position raw)
    nodeOffset@(Offset current) = offsetFrom body.home.marker position
    Offset previous = body.nodeOffset
    Velocity prior = body.velocity
    Milliseconds smoothing = Motion.velocitySmoothing
    component axis pinned impulse
      | axis point /= axis raw || world.environment.reduced = 0.0
      | pinned =
          let
            prev = axis prior
            change = axis current - axis previous
          in
            prev + (change / dt - prev) * (1.0 - exp (-dt / smoothing))
      | otherwise = impulse / dt
    velocity = Velocity
      { x: component _.x (Node.pinnedX particle) particle.vx
      , y: component _.y (Node.pinnedY particle) particle.vy
      }
    stopped = distance nodeOffset < Pixels 0.1 && speed velocity < 0.002
    returningHome = body.relation == Motion.Independent
      || (isHolding step && body.relation == Motion.Parent)
  in
    if returningHome && stopped
    then body { nodeOffset = zeroOffset, velocity = stationary, labelAdjustment = Spacing.noAdjustment }
    else body
      { nodeOffset = nodeOffset
      , velocity = velocity
      , labelAdjustment = Spacing.fitLabel world.environment body.home body.labelAdjustment nodeOffset
      }

advance :: World -> Milliseconds -> Step -> Effect World
advance simulation@(World world) elapsed step = do
  let
    dt = clamp (Milliseconds 0.25) maxStep elapsed
  -- Hylograph mutates particles, so each tick needs a fresh set
  particles <- map (prepareParticle simulation step dt) <$> pure world.particles
  unless world.environment.reduced $ applyForces simulation step dt particles
  Tick.integrate 1.0 particles
  pure $ World $ world { particles = map (updateParticle simulation step dt) particles }

settlingDuration :: World -> Milliseconds
settlingDuration (World world) =
  Motion.settlingDuration $ foldl (\d body -> max d (distance body.nodeOffset)) (Pixels 0.0)
    world.particles
