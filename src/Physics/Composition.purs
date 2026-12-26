module Physics.Composition (arrange) where

import Prelude

import Data.Array as Array
import Data.Foldable (for_)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Nullable (null, notNull)
import Data.Number (sqrt)
import Effect (Effect)
import Graph.Connections (Connections, parentOf)
import Graph.Geometry (Distance(..), Position(..))
import Graph.Layout (Canvas, Measured, Viewport(..), initialPositions, regionFor)
import Graph.Model (Node(..))
import Graph.Placement (LayoutIssue(..), LayoutMode(..), betterLayout, placeGraph)
import Hylograph.Forces.Contain as Contain
import Hylograph.Forces.Link as Link
import Hylograph.Forces.ManyBody as ManyBody
import Hylograph.Forces.Node as Node
import Hylograph.Forces.Random as Random
import Hylograph.Forces.RectCollide as RectCollide
import Hylograph.Forces.Tick as Tick
import Hylograph.Forces.Towards as Towards
import Random.LCG (Seed, lcgNext)

-- Spend extra attempts only when a connection or node is hidden
shouldRetry :: Int -> LayoutIssue -> Boolean
shouldRetry tried = case _ of
  Clear -> false
  Underfilled -> tried < preferredAttempts
  Crossing -> tried < preferredAttempts
  Ambiguous -> tried < preferredAttempts
  Obscured -> tried < maximumAttempts
  NoRoom -> tried < maximumAttempts
  where
  preferredAttempts = 8
  maximumAttempts = 24

arrange :: LayoutMode -> Seed -> Canvas -> Connections -> Array Measured -> Effect (Array Measured)
arrange mode seed canvas connections measured = do
  let
    desktopDensity = 0.85
    idealSpacing = sqrt (canvas.width * canvas.height / toNumber (Array.length measured))
    spacing =
      Pixels $ if canvas.viewport == Mobile then idealSpacing else idealSpacing * desktopDensity
    tryLayout candidateSeed = do
      let
        initial = initialPositions candidateSeed canvas connections
      settled <- settle canvas connections spacing measured initial
      pure $ placeGraph Fresh canvas connections spacing settled
    findBestLayout tried candidateSeed best
      | shouldRetry tried best.worst = do
        result <- tryLayout candidateSeed
        findBestLayout (tried + 1) (lcgNext candidateSeed) (betterLayout best result)
      | otherwise = pure best.layout
  case mode of
    -- Avoid a full reshuffle when the new connection already fits
    Rebalance -> findBestLayout 0 seed (placeGraph Rebalance canvas connections spacing measured)
    Fresh -> tryLayout seed >>= findBestLayout 1 (lcgNext seed)

settle ::
  Canvas ->
  Connections ->
  Distance ->
  Array Measured ->
  Array { node :: Node, marker :: Position } ->
  Effect (Array Measured)
settle canvas connections (Pixels spacing) measured initial = do
  random <- Random.lcg
  let
    { width, height } = canvas
    mobile = canvas.viewport == Mobile
    linkStrength = 0.55
    repulsion = 0.024
    attractionStrength = 0.082
    boundaryStrength = 0.45
    velocityRetention = 0.55
    particle { node, bounds } = do
      let
        Position p =
          fromMaybe bounds.marker $ _.marker <$> Array.find (\n -> n.node == node) initial
        pin = if node == Care || node == Jay then notNull else const null
      { x: p.x, y: p.y, vx: 0.0, vy: 0.0, start: p, fx: pin p.x, fy: pin p.y, node, bounds }
    hasChildren node = Array.any (\child -> parentOf connections child.node == Just node) measured
    relativeLength parent node
      | mobile && parent == Care = 1.05
      | mobile || hasChildren node = 0.6
      | otherwise = 0.45
    edge target { node } = do
      parent <- parentOf connections node
      source <- Array.findIndex (\entry -> entry.node == parent) measured
      pure { source, target, length: spacing * relativeLength parent node }
    edges = Array.catMaybes $ Array.mapWithIndex edge measured
    padding = spacing * if mobile then 0.35 else 0.2
    region { node } = do
      let
        { top, bottom } = regionFor canvas connections node
      Contain.within
        $ Contain.rectangle padding (top + padding) (width - padding) (bottom - padding)
    -- The forces update this private array of particles in place
    particles = map particle measured
    links = Link.initialize
      ( Link.defaultConfig
          { distance = _.length, strength = Link.strengthPerLink (const linkStrength) }
      )
      random particles edges
    charge = ManyBody.initialize
      ( ManyBody.defaultConfig
          { strength = const (-repulsion * spacing * spacing), distanceMin = 25.0, theta = 0.0 }
      )
      random particles
    attraction = Towards.initialize
      { target: \p -> if mobile then p.start else { x: width / 2.0, y: height / 2.0 }
      , strength: const attractionStrength
      }
      particles
    boundaries = Contain.initialize
      { region
      , radius: const 0.0
      , halfWidth: \p -> if mobile then 0.0 else p.bounds.label.halfWidth
      , halfHeight: \p -> if mobile then 0.0 else p.bounds.label.halfHeight
      , strength: boundaryStrength
      , hard: false
      }
      particles
    collisions = RectCollide.initialize
      ( RectCollide.defaultConfig
          { halfWidth = \p -> max p.bounds.label.halfWidth (spacing * 0.22) + 6.0
          , halfHeight = \p -> p.bounds.radius + p.bounds.label.halfHeight + 13.0
          , heldX = Node.pinnedX
          , heldY = Node.pinnedY
          }
      )
      particles
    steps = 36
  -- Keep collision and containment at full strength as the other forces cool
  for_ (Array.range steps 1) \step -> do
    let
      t = toNumber step / toNumber steps
      alpha = t * t
    Link.apply links alpha
    ManyBody.apply charge alpha
    Towards.apply attraction alpha
    RectCollide.apply collisions
    Contain.apply boundaries
    Tick.integrate velocityRetention particles
  let
    settled p = { node: p.node, bounds: p.bounds { marker = Position { x: p.x, y: p.y } } }
  pure $ map settled particles
