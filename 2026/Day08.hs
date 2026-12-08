module Main where

import Parser
import Utilities

import Control.Applicative
import Data.List

-- Input processing

type Input = (String, Int, Int)

parse :: String -> Input
parse = runParser algorithm
  where
    algorithm = (,,) <$
        string "Seed: " <*> some letter <* char '\n' <*
        string "Password start: " <*> nat <* char '\n' <*
        string "Password length: " <*> nat <* char '\n'

-- Part One

-- start is index counting from 1
solve1 :: Input -> String
solve1 (seed, start, len) = take len (drop (start-1) (expand seed))

expand :: [a] -> [a]
expand seed = full
  where
    full = seed ++ concatMap reverse (zipWith take [1..] (tails full))

testInput :: String
testInput = "\
    \Seed: abcde\n\
    \Password start: 60\n\
    \Password length: 8\n\
    \"

tests1 :: [(String, String)]
tests1 = [(testInput, "dceacbed")]

-- Part Two

solve2 :: Input -> String
solve2 (seed, start, len) =
    [seed!!seedIndex seed_len (start' + n - 1) | n <- [0..len-1]]
  where
    start' = start + 100000000000000
    seed_len = length seed

-- Work backwards through the expansion of the first part.
-- seedIndex len n = index within the seed of the value copied to index n
-- (all indices counting from zero)
seedIndex :: Int -> Int -> Int
seedIndex len = until (< len) (trianglePos . subtract len)

-- After the seed comes a triangle of copied values of lengths 1, 2, ...
-- To work out which index the value at position n was copied from,
-- determine which row of the triangle n is in, and its position in
-- that row.
trianglePos :: Int -> Int
trianglePos n = row + triangle_size row - n - 2
  where
    long_n = toInteger n
    row = fromInteger (bsearch (\ r -> triangle_size r > long_n))
    triangle_size r = r*(r+1) `div` 2

tests2 :: [(String, String)]
tests2 = [(testInput, "edebcaac")]

main :: IO ()
main = do
    s <- readFile "input/08.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    putStrLn (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    putStrLn (solve2 input)
