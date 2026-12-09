module Main where

import LinearSystem

import Geometry
import Parser
import Utilities

import Control.Applicative
import Data.Map (Map, (!))
import qualified Data.Map as Map

-- Input processing

type Input = [Clue]
data Clue
    = Absolute Name Position
    | Relative Name Position Name
    | Between Name Name Name
    deriving (Eq, Ord, Show)
type Name = String

parse :: String -> Input
parse = map (runParser clue) . lines
  where
    clue =
        Absolute <$> name <* string " is at " <*> pos <|>
        Relative <$> name <* string " is " <*> rpos <* string " from " <*> name <|>
        Between <$> name <* string " is between " <*> name <* string " and " <*> name
    pos = Position <$> int <* char ',' <*> int
    rpos = Position <$> rint <* char ',' <*> rint
    rint = negate <$ char '-' <*> nat <|> char '+' *> nat
    name = some letter

-- Part One

-- For part one, it suffices to treat each clue as a definition
positions1 :: [Clue] -> Map Name Position
positions1 clues = m
  where
    m = Map.fromList (map value clues)
    value (Absolute n p) = (n, p)
    value (Relative n p n') = (n, p .+. m!n')
    value (Between n n1 n2) = (n, between (m!n1) (m!n2))

between :: Position -> Position -> Position
between (Position x1 y1) (Position x2 y2) =
    Position ((x1+x2) `div` 2) ((y1+y2) `div` 2)

solve1 :: Input -> String
solve1 clues = showPosition (positions1 clues!"SHOVEL")

showPosition :: Position -> String
showPosition (Position x y) = show x ++ "," ++ show y

testInput :: String
testInput = "\
    \A is at 10606,13707\n\
    \B is +17,-161 from A\n\
    \C is -91,+60 from D\n\
    \E is at 10379,13888\n\
    \G is +0,-0 from H\n\
    \SHOVEL is between F and C\n\
    \F is at 9960,13817\n\
    \D is between E and B\n\
    \"

tests1 :: [(String, String)]
tests1 = [(testInput, "10185,13797")]

-- Part Two

-- Part two requires a linear solver
positions2 :: [Clue] -> Map Name Position
positions2 clues = case reduceLinearSystem (map equation clues) of
    Nothing -> error "inconsistent system"
    Just (m, _) -> Map.map dividePos m

equation :: Clue -> Equation Name Position
equation (Absolute n p) =
    Map.singleton n 1 :=: p
equation (Relative n p n') =
    Map.fromList [(n, 1), (n', -1)] :=: p
equation (Between n n1 n2) =
    Map.fromList [(n1, 1), (n2, 1), (n, -2)] :=: zero

-- This division will be exact
dividePos :: (Position, Int) -> Position
dividePos (Position x y, d) = Position (x `div` d) (y `div` d)

solve2 :: Input -> String
solve2 clues = showPosition (positions2 clues!"X")

main :: IO ()
main = do
    s <- readFile "input/07.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    putStrLn (solve1 input)
    putStrLn (solve2 input)
