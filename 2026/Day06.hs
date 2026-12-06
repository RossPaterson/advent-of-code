module Main where

import Geometry
import Graph
import Parser
import Utilities

import Data.List
import Data.Maybe
import Data.Map (Map, (!))
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- Input processing

type Input = [Instruction]

data Instruction = Wire Node [Node]
    deriving (Eq, Ord, Show)
type Node = Int

parse :: String -> Input
parse = map (runParser wire) . lines
  where
    wire = Wire <$> nat <* char '-' <*> (nat `sepBy1` char ',')

-- Part One

-- visualize the undirected graph described by the wiring instructions
visualize :: [Instruction] -> String
visualize ws =
    undirectedGV $ [(show n1, show n2, []) | Wire n1 ns <- ws, n2 <- ns]

-- convert the wiring instructions to a bidirectional graph
edges :: [Instruction] -> Map Node [Node]
edges ws = Map.fromListWith (++)
    [w | Wire n ns <- ws, n' <- ns, w <- [(n,[n']), (n',[n])]]

-- A corner node has only two neighbours
isCorner :: Map Node [Node] -> Node -> Bool
isCorner g n = length (g!n) == 2

-- positions in the rectangular grid that the graph is assumed to define
positions :: Map Node [Node] -> Map Node Position
positions g = Map.intersectionWith Position xs ys
  where
    -- pick an arbitrary corner as the origin
    cornerO = head (filter (isCorner g) (Map.keys g))
    -- find the two nearest corners
    [_, cornerX, cornerY, _] =
        filter (isCorner g) $ concat $ bfs (g!) [cornerO]
    -- distances from each of these corners
    distO = distFrom g [cornerO]
    distX = distFrom g [cornerX]
    distY = distFrom g [cornerY]
    -- The edge between two adjacent corners is the shortest path between them.
    -- The x- and y-coordinates are distances from the respective edges.
    ys = distFrom g (onShortestPath distO distX)
    xs = distFrom g (onShortestPath distO distY)

-- shortest distance from any of the nodes in the start list
distFrom :: Map Node [Node] -> [Node] -> Map Node Int
distFrom g starts =
    Map.fromList [(n, d) |
        (d, ns) <- zip [0..] $ bfs (g!) starts, n <- ns]

-- nodes whose distances have the least sum
onShortestPath :: (Ord a) => Map a Int -> Map a Int -> [a]
onShortestPath dist1 dist2 = [k | (k, d) <- Map.assocs dist12, d == min_d]
  where
    dist12 = Map.intersectionWith (+) dist1 dist2
    min_d = minimum dist12

solve1 :: Input -> Int
solve1 = middle . reverseMap . positions . edges

-- map from values to keys (assumed one-to-one)
reverseMap :: (Ord a, Ord b) => Map a b -> Map b a
reverseMap m = Map.fromList [(b, a) | (a, b) <- Map.assocs m]

-- middle square of the grid (assuming both dimensions odd)
middle :: Map Position a -> a
middle m = m!(Position ((xmin+xmax) `div` 2) ((ymin+ymax) `div` 2))
  where
    bbox = boundingBox (Map.keys m)
    Position xmin ymin = minCorner bbox
    Position xmax ymax = maxCorner bbox

testInput :: String
testInput = "\
    \7-8\n\
    \6-9,8\n\
    \1-4,6\n\
    \5-7,6,2\n\
    \9-2,4\n\
    \3-1\n\
    \8-3\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 6)]

-- Part Two

-- ways of orienting the grid
data Orientation = Orientation {
    negateX :: Bool,
    negateY :: Bool,
    reflect :: Bool -- after any negation
    }
    deriving (Show)

allOrientations :: [Orientation]
allOrientations =
    Orientation <$> [False, True] <*> [False, True] <*> [False, True]

-- transform a position according to an orientation of the grid
orient :: Orientation -> Position -> Position
orient o (Position x y)
  | reflect o = Position y' x'
  | otherwise = Position x' y'
  where
    x' = if negateX o then -x else x
    y' = if negateY o then -y else y

-- target positions for nodes labelled 1, 2 and 3
target1, target2, target3 :: Position
target1 = Position 47 30
target2 = Position 29 59
target3 = Position 56 35

-- Find a matching orientation and an offset to add after reorienting,
-- to map the positions labelled 1, 2 and 3 to the target positions.
orientGrid :: Map Node Position -> (Orientation, Position)
orientGrid m = case filter matching allOrientations of
    [o] -> (o, target1 .-. orient o p1)
    _ -> error "no matching orientation"
  where
    p1 = m!1
    matching o =
        orient o (m!2 .-. p1) == target2 .-. target1 &&
        orient o (m!3 .-. p1) == target3 .-. target1

-- Orient and shift the grid onto the target positions and report the
-- position of 2026.
solve2 :: Input -> (Int, Int)
solve2 ws = (x, y)
  where
    m = positions (edges ws)
    (o, offset) = orientGrid m
    Position x y = orient o (m!2026) .+. offset

main :: IO ()
main = do
    s <- readFile "input/06.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    print (solve2 input)
