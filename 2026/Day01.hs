module Main where

import Utilities

import Data.List (unfoldr)

-- Input processing

type Input = [Int]

parse :: String -> Input
parse = readNumbers

-- Part One

-- product of the 3 most common numbers
solve1 :: Input -> Int
solve1 = product . take 3 . map fst . unfoldr (maxViewOn snd) . frequency

testInput :: String
testInput = "\
    \57\n\
    \57\n\
    \55\n\
    \57\n\
    \76\n\
    \78\n\
    \57\n\
    \45\n\
    \43\n\
    \78\n\
    \43\n\
    \76\n\
    \43\n\
    \78\n\
    \57\n\
    \45\n\
    \57\n\
    \76\n\
    \43\n\
    \43\n\
    \76\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 186276)]

-- Part Two

-- product of the 3 least common numbers
solve2 :: Input -> Int
solve2 = product . take 3 . map fst . unfoldr (minViewOn snd) . frequency

tests2 :: [(String, Int)]
tests2 = [(testInput, 193050)]

main :: IO ()
main = do
    s <- readFile "input/01.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
