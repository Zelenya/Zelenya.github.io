module Graph.Layout
  ( Viewport(..)
  , Canvas
  , Measured
  , inContactGroup
  , regionFor
  , Branches
  , branches
  , initialPositions
  )
  where

import Prelude

import Control.Monad.State (evalState, get, modify_)
import Data.Array as Array
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), maybe)
import Data.Number (abs, pi)
import Graph.Connections (Connections, lineage, parentOf, seededOrder)
import Graph.Geometry (NodeBounds, Offset(..), Position(..), Radians(..), unitVector)
import Graph.Model (findNode, Node(..), nodes)
import Hylograph.Forces.Contain as Contain
import Random.LCG (Seed, lcgM, lcgNext, unSeed)

data Viewport = Desktop | Mobile
  derive (Eq)

type Canvas = { width :: Number, height :: Number, viewport :: Viewport }

type Measured = { node :: Node, bounds :: NodeBounds }

inContactGroup :: Branches -> Node -> Boolean
inContactGroup graph node = node == Jay || graph.parent node == Just Jay

contactRegion :: Number -> { greeting :: Number, bottom :: Number }
contactRegion height = { greeting: bottom * 0.36, bottom }
  where
  bottom = height * 0.13

regionFor :: Canvas -> Branches -> Node -> Contain.Region
regionFor { viewport, width, height } graph node = case viewport of
  Desktop -> strip 0.0 height
  Mobile
    | node == Jay -> strip 0.0 bottom
    | inContactGroup graph node -> strip greeting bottom
    | otherwise -> strip bottom height
  where
  strip top = Contain.rectangle 0.0 top width
  { greeting, bottom } = contactRegion height

-- All seeds and placement passes share the same tree
type Branches = { parent :: Node -> Maybe Node, size :: Node -> Int, path :: Node -> Array Node }

branches :: Connections -> Branches
branches connections = { parent: parentOf connections, size, path }
  where
  size = maybe 0 _.count <<< lookup
  path = maybe [] _.path <<< lookup
  paths = map (lineage connections) nodes
  entry node trail =
    { node, path: trail, count: Array.length (Array.filter (Array.elem node) paths) }
  lookup = findNode (Array.zipWith entry nodes paths)

-- Alternate sides on tall canvases so the two largest branches grow in opposite directions.
initialPositions :: Seed -> Canvas -> Branches -> Array { node :: Node, marker :: Position }
initialPositions seed { width, height, viewport } graph =
  placeBranch Care center axis <> placeBranch Jay contact (Radians $ pi / 2.0)
  where
  { order, next } = seededOrder seed nodes
  sample = (\s -> toNumber (unSeed s) / toNumber lcgM) <$> (get <* modify_ lcgNext)
  centered range = (\n -> (n - 0.5) * range) <$> sample
  choose a b = (\n -> if n < 0.5 then a else b) <$> sample
  { tilt, handedness, rotation, contactOffset, firstSkew, secondSkew, contactDepth } =
    flip evalState next ado
      tilt <- centered 1.6
      handedness <- choose 1.0 (-1.0)
      rotation <- choose 0.0 pi
      contactOffset <- (\n -> 0.30 + 0.07 * n) <$> sample
      firstSkew <- centered 0.5
      secondSkew <- centered 0.5
      contactDepth <- (\n -> 0.78 + 0.08 * n) <$> sample
      in { tilt, handedness, rotation, contactOffset, firstSkew, secondSkew, contactDepth }
  longAxis = if height > width then pi / 2.0 else 0.0
  -- Turn the Play and Art side of the fan along the taller phone canvas
  lean = if viewport == Mobile then -handedness * abs tilt else tilt
  axis = Radians $ longAxis + lean + rotation
  skew index
    | index < 2 = 0.0
    | index == 2 || viewport == Mobile = firstSkew
    | otherwise = secondSkew
  contact = case viewport of
    Mobile -> Position { x: width / 2.0, y: (contactRegion height).greeting }
    Desktop -> Position { x: width * (0.5 + side * contactOffset), y: height * contactDepth }
      where
      -- Leave the downward end of the tilted axis free
      Offset direction = unitVector axis
      side = if direction.y * direction.x > 0.0 then -1.0 else 1.0
  placeBranch node marker@(Position p) (Radians direction) =
    Array.cons { node, marker } $ Array.concat $ Array.zipWith placeChild angles branch
    where
    branch = children node
    count = toNumber (Array.length branch)
    slot index = case viewport of
      Desktop -> toNumber index * 2.0 / count
      Mobile -> toNumber (index `mod` 2) + toNumber (index / 2) * 2.0 / count
    around index _ = Radians $ direction + handedness * slot index * pi + skew index
    outward index _ =
      Radians $ direction + branchSpread (handedness * ((toNumber index + 0.5) / count - 0.5))
    deviation (Radians angle) = abs (angle - direction)
    -- Give the largest subtree the most outward direction
    angles
      | isDominantBranch node = Array.mapWithIndex around branch
      | otherwise = Array.sortWith deviation $ Array.mapWithIndex outward branch
    placeChild angle child = placeBranch child point angle
      where
      Offset ray = unitVector angle
      reach = if isDominantBranch child then 0.45 else 1.0
      point = Position
        { x: p.x + reach * horizontalReach * ray.x, y: p.y + reach * verticalReach * ray.y }
  center = Position { x: width / 2.0, y: height / 2.0 }
  isDominantBranch node = graph.size node * 2 > Array.length nodes
  -- Keep the pencil flight short. On desktop the other spokes stay in seeded order.
  -- On mobile the size tie-break puts Art and Play on the same side of the fan.
  pencilPair node = node == Play || node == Art
  bySize a b = compare (graph.size b) (graph.size a) <> compare (b == Art) (a == Art)
  sortChildren parent
    | parent == Care && viewport == Desktop = Array.sortWith pencilPair
    | otherwise = Array.sortBy bySize
  children parent
    | graph.size parent == 1 = []
    | otherwise = sortChildren parent $ Array.filter (graph.parent >>> eq (Just parent)) order
  -- Leave room for the outer links to keep growing away from Care
  horizontalReach = width * 0.12
  verticalReach = height * if viewport == Mobile then 0.14 else 0.12
  branchSpread fraction = fraction * 0.75 * pi
