module Main where

import Graph
import Parser
import Utilities

import Control.Applicative
import Numeric (showOct)

-- Input processing

type Input = [Button]

data Button
    = Append Int
    | Mult Int
    | Div Int
    | Replace Char Char
    | Octal
    | Backspace
    deriving (Eq, Ord, Show)

parse :: String -> Input
parse = map (runParser button) . words
  where
    button = char '[' *> label <* char ']'
    label =
        Append <$> nat <|>
        Mult <$ char '*' <*> nat <|>
        Div <$ char '/' <*> nat <|>
        Replace <$> digit <* string "->" <*> digit <|>
        Octal <$ string "oct" <|>
        Backspace <$ string "bksp"

-- Part One

-- result of pushing a button when the given number is displayed
result :: Button -> Int -> Int
result (Append a) n = n*10 + a
result (Mult a) n = a*n
result (Div a) n = n `div` a
result (Replace c1 c2) n = read [if c == c1 then c2 else c | c <- show n]
result Octal n = read (showOct n "")
result Backspace n = n `div` 10

-- possible results using all buttons
results :: [Button] -> Int -> [Int]
results buttons n = [result b n | b <- buttons]

-- sum of values reachable with at most 3 button presses
solve1 :: Input -> Int
solve1 buttons = sum $ concat $ take 4 $ bfs (results buttons) [0]

testInput :: String
testInput = "\
    \[9] [*9] [/2] [1->9] [oct] [bksp]\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 4268)]

-- Part Two

-- sum of values reachable with any number of button presses, but without
-- going higher than 4 digits
solve2 :: Input -> Int
solve2 buttons = sum $ concat $ bfs (filter (<10000) . results buttons) [0]

tests2 :: [(String, Int)]
tests2 = [(testInput, 35332647)]

main :: IO ()
main = do
    s <- readFile "input/05.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
