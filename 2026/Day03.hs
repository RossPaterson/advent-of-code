module Main where

import Geometry
import Utilities

import Data.Set (Set)
import qualified Data.Set as Set

-- Input processing

-- positions of the trees
type Input = Set Position

parse :: String -> Input
parse s = Set.fromList [p | (p, c) <- readGrid s, c == '#']

-- Part One

-- Positions of the other three corners of a square, given one corner
-- and the relative offset of the next corner
otherCorners :: Position -> Position -> [Position]
otherCorners p c1 = [p .+. c | c <- [c1, c2, c1 .+. c2]]
  where
    c2 = rotateSectors 1 c1

solve1 :: Input -> Int
solve1 ps =
    length [(p, y) |
        p <- Set.elems ps, y <- [1..maxSide],
        and [Set.member p' ps | p' <- otherCorners p (Position 0 y)]]
  where
    box = boundingBox ps
    maxSide = distance (minCorner box) (maxCorner box) `div` 2

testInput1 :: String
testInput1 = "\
    \#...#\n\
    \.....\n\
    \.....\n\
    \.....\n\
    \#...#\n\
    \\n\
    \.#..#\n\
    \.....\n\
    \.....\n\
    \.#..#\n\
    \.....\n\
    \\n\
    \.....\n\
    \.....\n\
    \.##..\n\
    \.##..\n\
    \.....\n\
    \\n\
    \#.###\n\
    \.##.#\n\
    \##.##\n\
    \.#.#.\n\
    \.##.#\n\
    \"

testInput2 :: String
testInput2 = "\
    \#..#\n\
    \.##.\n\
    \.##.\n\
    \#..#\n\
    \\n\
    \#...#\n\
    \.....\n\
    \..#.#\n\
    \.....\n\
    \#.#.#\n\
    \\n\
    \#...#..\n\
    \.......\n\
    \..#...#\n\
    \.......\n\
    \#...#..\n\
    \.......\n\
    \..#...#\n\
    \\n\
    \.##..\n\
    \.##.#\n\
    \.....\n\
    \#.##.\n\
    \..##.\n\
    \"

testInput5 :: String
testInput5 = "\
    \#.#.#\n\
    \.....\n\
    \#.#.#\n\
    \.....\n\
    \#.#.#\n\
    \"

testInput30 :: String
testInput30 = "\
    \#####\n\
    \#####\n\
    \#####\n\
    \#####\n\
    \#####\n\
    \"

tests1 :: [(String, Int)]
tests1 =
    zip (paragraphs testInput1) (repeat 1) ++
    zip (paragraphs testInput2) (repeat 2) ++
    [(testInput5, 5), (testInput30, 30)]

-- Part Two

solve2 :: Input -> Int
solve2 ps =
    length [(p, x, y) |
        p <- Set.elems ps, x <- [0..maxSide], y <- [1..maxSide],
        and [Set.member p' ps | p' <- otherCorners p (Position x y)]]
  where
    box = boundingBox ps
    maxSide = distance (minCorner box) (maxCorner box) `div` 2

testInputR1 :: String
testInputR1 = "\
    \#...#\n\
    \.....\n\
    \.....\n\
    \.....\n\
    \#...#\n\
    \\n\
    \.#...\n\
    \....#\n\
    \.....\n\
    \#....\n\
    \...#.\n\
    \\n\
    \..#..\n\
    \.....\n\
    \#...#\n\
    \.....\n\
    \..#..\n\
    \\n\
    \....#..\n\
    \.......\n\
    \#......\n\
    \.......\n\
    \......#\n\
    \.......\n\
    \..#....\n\
    \"

testInputR6 :: String
testInputR6 = "\
    \#..#..#\n\
    \.......\n\
    \.......\n\
    \#..#..#\n\
    \.......\n\
    \.......\n\
    \#..#..#\n\
    \\n\
    \..#....\n\
    \....#..\n\
    \.#....#\n\
    \...#...\n\
    \#....#.\n\
    \..#....\n\
    \....#..\n\
    \"

testInputR5 :: String
testInputR5 = "\
    \#.###\n\
    \.##.#\n\
    \##.##\n\
    \.#.#.\n\
    \.##.#\n\
    \"

testInputR196 :: String
testInputR196 = "\
    \#######\n\
    \#######\n\
    \#######\n\
    \#######\n\
    \#######\n\
    \#######\n\
    \#######\n\
    \"

tests2 :: [(String, Int)]
tests2 =
    zip (paragraphs testInputR1) (repeat 1) ++
    zip (paragraphs testInputR6) (repeat 6) ++
    [(testInputR5, 5), (testInputR196, 196)]

main :: IO ()
main = do
    s <- readFile "input/03.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
