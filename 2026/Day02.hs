module Main where

import Utilities

import Data.List
import Data.Maybe

-- Input processing

type Input = [Colour]

data Colour = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Bounded, Eq, Ord, Enum, Show)

-- one-letter names of the above colours, in the same order
colours :: String
colours = "roygbv"

parseColour :: Char -> Maybe Colour
parseColour c = fmap toEnum (elemIndex c colours)

parse :: String -> Input
parse = mapMaybe parseColour

-- Part One

-- number of colours (same as length colours)
numColours :: Int
numColours = fromEnum (maxBound::Colour) + 1

-- Distance from c1 to c2, cycling around the list of colours
distance :: Colour -> Colour -> Int
distance c1 c2 = (fromEnum c2 - fromEnum c1 - 1) `mod` numColours + 1

-- Total distance moved, starting from Red and moving forward in the
-- cycle of colours to the next colour in the input
solve1 :: Input -> Int
solve1 cs = sum (zipWith distance (Red:cs) cs)

tests1 :: [(String, Int)]
tests1 = [("obbvb", 16), ("roygbv", 11), ("vbgyor", 30), ("vvvvvv", 35)]

-- Part Two

-- Total distance with a rearranged program: at each stage, choose the
-- remaining colour most distant from the current one, and then all the
-- other entries of that colour.
stretch :: Colour -> [(Colour, Int)] -> Int
stretch current cns = case maxViewOn (distance current . fst) cns of
    Nothing -> 0
    Just ((c, n), cns') ->
        distance current c + (n-1)*numColours + stretch c cns'

-- Total distance moved, but with the program reordered to always move
-- the longest distance at each step.  This means that all the entries
-- of the same colour will be considered together, so group them first.
solve2 :: Input -> Int
solve2 = stretch Red . frequency

tests2 :: [(String, Int)]
tests2 = [
    ("rybryb", 32),
    ("vrvbvg", 33),
    ("groovyyoyo", 55),
    ("roygbvroygbvroygbv", 103)]

main :: IO ()
main = do
    s <- readFile "input/02.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
