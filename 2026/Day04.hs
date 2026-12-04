module Main where

import Utilities

import Data.List
import Data.Maybe

-- Input processing

type Input = [Barcode]
type Barcode = [Maybe Colour]

data Colour = Red | Orange | Yellow | Green | Blue | Violet
    deriving (Bounded, Eq, Ord, Enum, Show)

-- one-letter names of the above colours, in the same order
colours :: String
colours = "roygbv"

parseColour :: Char -> Maybe Colour
parseColour c = fmap toEnum (elemIndex c colours)

parse :: String -> Input
parse = map (map parseColour) . lines

-- Part One

solve1 :: Input -> Int
solve1 = sum . map minRepeat

-- shortest pattern that covers the list
minRepeat :: Barcode -> Int
minRepeat b = head [n | n <- [1..length b], covers n b]

-- the list is covered by repetitions of a pattern of length n
covers :: Int -> Barcode -> Bool
covers n mb_cs =
    and [allSame (catMaybes part) | part <- transpose (takes n mb_cs)]

-- all elements of the list are the same
allSame :: (Eq a) => [a] -> Bool
allSame [] = True
allSame (x:xs) = and (zipWith (==) xs (x:xs))

testInput1 :: String
testInput1 = "\
    \rgbrgbrgbr\n\
    \?rv\n\
    \o??v???y\n\
    \??bg?v??\n\
    \??b?????\n\
    \???\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput1, 16)]

-- Part Two

solve2 :: Input -> Int
solve2 = minRepeat . concat

testInput2 :: String
testInput2 = "\
    \rro??\n\
    \?g\n\
    \?g???\n\
    \??r?????\n\
    \??g?\n\
    \??\n\
    \yy?v?o\n\
    \???v\n\
    \b?g??\n\
    \?y??v?or\n\
    \????r?o\n\
    \??\n\
    \?????\n\
    \?r??v?r\n\
    \"

tests2 :: [(String, Int)]
tests2 = [(testInput2, 16)]

main :: IO ()
main = do
    s <- readFile "input/04.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
