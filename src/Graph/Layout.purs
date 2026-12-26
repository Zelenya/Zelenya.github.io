module Graph.Layout
  ( Viewport(..)
  , Canvas
  , Measured
  , LayoutRegion
  , inContactGroup
  , regionFor
  , branchSize
  , initialPositions
  ) where

import Prelude

import Control.Monad.State (State, evalState, get, modify_)
import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..))
import Data.Number (abs, pi)
import Data.Traversable (for)
import Graph.Connections (Connections, lineage, parentOf)
import Graph.Geometry (NodeBounds, Offset(..), Position(..), Radians(..), unitVector)
import Graph.Model (Node(..), nodes)
import Random.LCG (Seed, lcgM, lcgNext, unSeed)

data Viewport = Desktop | Mobile
  derive (Eq)

type Canvas = { width :: Number, height :: Number, viewport :: Viewport }

type Measured = { node :: Node, bounds :: NodeBounds }

type LayoutRegion = { viewport :: Viewport, width :: Number, top :: Number, bottom :: Number }

inContactGroup :: Connections -> Node -> Boolean
inContactGroup connections node = node == Jay || parentOf connections node == Just Jay

contactRegion :: Number -> { greeting :: Number, bottom :: Number }
contactRegion height =
  let
    contactShare = 0.13
    greetingShare = 0.36
    bottom = height * contactShare
  in
    { greeting: bottom * greetingShare, bottom }

regionFor :: Canvas -> Connections -> Node -> LayoutRegion
regionFor { viewport, width, height } connections node =
  let
    full = { viewport, width, top: 0.0, bottom: height }
    { greeting, bottom } = contactRegion height
  in
    case viewport of
      Desktop -> full
      Mobile | node == Jay -> full { bottom = bottom }
      Mobile | inContactGroup connections node -> full { top = greeting, bottom = bottom }
      Mobile -> full { top = bottom }

branchSize :: Connections -> Node -> Int
branchSize connections =
  let
    paths = map (lineage connections) nodes
  in
    \node -> Array.length $ Array.filter (Array.elem node) paths

type Variation =
  { order :: Array Node
  , axis :: Radians
  , handedness :: Number
  , skew :: Int -> Radians
  , contact :: Position
  }

sample :: State Seed Number
sample = do
  seed <- get
  modify_ lcgNext
  pure $ toNumber (unSeed seed) / toNumber lcgM

variation :: Canvas -> State Seed Variation
variation { width, height, viewport } = do
  ranked <- for nodes \node -> do
    rank <- sample
    pure { node, rank }
  let
    tiltRange = if viewport == Mobile then 1.1 else 1.6
    skewRange = 0.8
    centered range = (\n -> (n - 0.5) * range) <$> sample
    choose a b = (\n -> if n < 0.5 then a else b) <$> sample
  tilt <- centered tiltRange
  handedness <- choose 1.0 (-1.0)
  rotation <- choose 0.0 pi
  contactOffset <- (\n -> 0.30 + 0.07 * n) <$> sample
  firstSkew <- centered skewRange
  secondSkew <- centered skewRange
  contactDepth <- (\n -> 0.78 + 0.08 * n) <$> sample
  let
    longAxis = if height > width then pi / 2.0 else 0.0
    axis = Radians $ longAxis + tilt + rotation
    skew index
      | index < 2 = Radians 0.0
      | index == 2 || viewport == Mobile = Radians firstSkew
      | otherwise = Radians secondSkew
    contact = case viewport of
      Mobile -> Position { x: width / 2.0, y: (contactRegion height).greeting }
      Desktop ->
        let
          -- Use the corner opposite the branch that grows downwards
          Offset direction = unitVector axis
          side = if direction.y * direction.x > 0.0 then -1.0 else 1.0
        in
          Position { x: width * (0.5 + side * contactOffset), y: height * contactDepth }
  pure
    { order: map _.node $ Array.sortWith _.rank ranked
    , axis
    , handedness
    , skew
    , contact
    }

-- Start the largest branches opposite each other on the long axis
initialPositions :: Seed -> Canvas -> Connections -> Array { node :: Node, marker :: Position }
initialPositions seed canvas@{ width, height, viewport } connections =
  let
    { order, axis, handedness, skew, contact } = evalState (variation canvas) seed
    subtreeSize = branchSize connections
    isDominantBranch node = subtreeSize node * 2 > Array.length nodes
    children parent = Array.sortBy (flip $ comparing subtreeSize) $
      Array.filter (\node -> parentOf connections node == Just parent) order
    horizontalReach = 0.17
    verticalReach = if viewport == Mobile then 0.115 else 0.18
    dominantReach = 0.45
    branchSpread fraction = fraction * 1.28 * pi
    placeBranch node marker@(Position p) (Radians direction) =
      let
        branch = children node
        count = toNumber (Array.length branch)
        slot index = toNumber (index `mod` 2) + toNumber (index / 2) * 2.0 / count
        around index _ =
          let
            Radians offset = skew index
          in
            Radians $ direction + handedness * slot index * pi + offset
        outward index _ = Radians $ direction + branchSpread (handedness * ((toNumber index + 0.5) / count - 0.5))
        deviation (Radians angle) = abs (angle - direction)
        -- Give the largest subtree the most outward direction
        angles
          | isDominantBranch node = Array.mapWithIndex around branch
          | otherwise = Array.sortWith deviation $ Array.mapWithIndex outward branch
        placeChild angle child =
          let
            Offset ray = unitVector angle
            reach = if isDominantBranch child then dominantReach else 1.0
            point = Position
              { x: p.x + reach * width * horizontalReach * ray.x
              , y: p.y + reach * (height * verticalReach) * ray.y
              }
          in
            placeBranch child point angle
      in
        Array.cons { node, marker } $ Array.concat $ Array.zipWith placeChild angles branch
    center = Position { x: width / 2.0, y: height / 2.0 }
  in
    placeBranch Care center axis <> placeBranch Jay contact (Radians $ pi / 2.0)
