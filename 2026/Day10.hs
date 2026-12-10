module Main where

import Geometry
import Graph
import Utilities

import Data.Map (Map, (!))
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set

-- Input processing

type Input = [Region]
type Region = (Set Position, Set Position, Set Position)

parse :: String -> Input
parse = map parseRegion . paragraphs

parseRegion :: String -> Region
parseRegion s =
    (Set.fromList (map fst pcs),
     Set.fromList [p | (p, c) <- pcs, c == '@'],
     Set.fromList [p | (p, c) <- pcs, c == 'S'])
  where
    pcs = [(p, c) | (p, c) <- readGrid s, c /= '#']

-- Part One

-- Each region consists of several disjoint mazes, each containing one
-- robot and one shelter.

-- Total time to move robots to shelters (one after the other)
moveAll :: Region -> Int
moveAll (paths, robots, shelters) =
    sum [length $ takeWhile (not . any finished ) $ bfs (moves paths) [r] |
        r <- Set.elems robots]
  where
    finished p = Set.member p shelters

-- Possible moves in the maze from a given position
moves :: Set Position -> Position -> [Position]
moves paths p = filter (`Set.member` paths) [p .+. u | u <- unitVectors]

solve1 :: Input -> Int
solve1 = product . map moveAll

testInput :: String
testInput = "\
    \###################\n\
    \#@#...#@....#@....#\n\
    \#.#.#.#.###.#.#####\n\
    \#...#.#.#.#.#.#...#\n\
    \#.#####.#.#.#.#.#.#\n\
    \#....S#...#S#...#S#\n\
    \###################\n\
    \\n\
    \#########################\n\
    \#@..#.#@....#@..#.#@....#\n\
    \#.###.#.#####.#.#.#####.#\n\
    \#.....#.#...#.#.#.#.#...#\n\
    \#####.#.#.###.###.#.#.###\n\
    \#....S#....S#....S#....S#\n\
    \#########################\n\
    \\n\
    \#########################\n\
    \#@..#...#@....#.#@......#\n\
    \#.#.#.#.#.#####.#.#.#####\n\
    \#.#...#.#.#.....#.#.....#\n\
    \#.#######.#.###.#.#####.#\n\
    \#...#...#.#...#.#.#...#.#\n\
    \#.#.#.###.###.#.#.###.#.#\n\
    \#.#....S#.....#S#...#..S#\n\
    \#########################\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 48384)]

-- Part Two

-- positions of all robots
type State = [Position]

-- Least number of broadcast moves to get all robots in position.
-- A safe choice for the lower bound is the Manhattan distance to the
-- reachable shelter, but a tighter bound uses maze distance.
moveAllTogether :: Region -> Int
moveAllTogether (paths, robots, shelters) =
    shortestDistance (movesTogether paths) (maxDist dists) (Set.elems robots)
  where
    dists =
        Map.fromList [(n, d) |
            (d, ns) <- zip [0..] (bfs (moves paths) (Set.elems shelters)),
            n <- ns]

-- minimum number of moves to get all the robots to their shelters if
-- they move through their mazes concurrently and independently
maxDist :: Map Position Int -> State -> Int
maxDist m ps = maximum [m!p | p <- ps]

-- move all robots simultaneously
movesTogether :: Set Position -> State -> [(Int, State)]
movesTogether paths ps =
    [(1, map (broadcast paths u) ps) | u <- unitVectors]

-- apply the same delta to each position, where possible
broadcast :: Set Position -> Position -> Position -> Position
broadcast paths delta p
  | Set.member p' paths = p'
  | otherwise = p
  where
    p' = p .+. delta

-- Length of the shortest path from the start to the goal, assuming that
-- lower_bound is a consistent lower bound on the distance to the goal,
-- and is also zero only at the goal.  This means we can simulate A*
-- with Dijkstra's algorithm by using lower_bound to shift edge costs
-- and adding lower_bound start to the final distance to compensate.
shortestDistance :: Ord a => (a -> [(Int, a)]) -> (a -> Int) -> a -> Int
shortestDistance adjacent lower_bound start =
    shifted_dist + lower_bound start
  where
    shifted_dist =
        fst $ head $ dropWhile ((/= 0) . lower_bound . snd) $
            shortestPaths (shiftWith lower_bound adjacent) [start]

-- shift a neighbour function by a lowerbound, to bias the search in
-- the direction of the goal
shiftWith :: (a -> Int) -> (a -> [(Int, a)]) -> a -> [(Int, a)]
shiftWith lb edges n = [(d + lb n' - lb n, n') | (d, n') <- edges n]

solve2 :: Input -> Int
solve2 = product . map moveAllTogether

tests2 :: [(String, Int)]
tests2 = [(testInput, 21*16*34)]

main :: IO ()
main = do
    s <- readFile "input/10.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
