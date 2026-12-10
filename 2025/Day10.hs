module Main where

import LinearSystem
import Parser
import Utilities
import Data.CompactSet (Set)
import qualified Data.CompactSet as Set

import Control.Applicative (some, (<|>))
import Data.List (maximumBy, subsequences)
import Data.Ord (comparing)
import Data.Map (Map)
import qualified Data.Map as Map

-- Input processing

type Input = [Machine]
type Machine = (Lights, [Button], Map SlotNo Int)
type Lights = Set SlotNo
type Button = Set SlotNo -- slots affected by the button
type SlotNo = Int -- position of indicator light or joltage level

parse :: String -> Input
parse = map (runParser machine) . lines
  where
    machine = (,,) <$> lights <* char ' ' <*> buttons <* char ' ' <*> joltage
    lights = setLights <$ char '[' <*> some light <* char ']'
    light = False <$ char '.' <|> True <$ char '#'
    buttons = button `sepBy1` char ' '
    button = Set.fromList <$ char '(' <*> numbers <* char ')'
    joltage = (Map.fromList . zip [0..]) <$ char '{' <*> numbers <* char '}'
    numbers = nat `sepBy1` char ','

setLights :: [Bool] -> Lights
setLights bs = Set.fromList [n | (n, b) <- zip [0..] bs, b]

-- Part One

solve1 :: Input -> Int
solve1 = sum . map fewestPresses

-- Since pressing a button a second time undoes its effect, we need only
-- consider pressing or not pressing each button.
fewestPresses :: Machine -> Int
fewestPresses (target, bs, _) =
    minimum $ map length $
    filter (\ sub_bs -> foldr xorSet Set.empty sub_bs == target) $
    subsequences bs

xorSet :: Set a -> Set a -> Set a
xorSet a b = Set.difference (Set.union a b) (Set.intersection a b)

testInput :: String
testInput = "\
    \[.##.] (3) (1,3) (2) (2,3) (0,2) (0,1) {3,5,4,7}\n\
    \[...#.] (0,2,3,4) (2,3) (0,4) (0,1,2) (1,2,3,4) {7,5,12,7,2}\n\
    \[.###.#] (0,1,2,3,4) (0,3,4) (0,1,2,4,5) (1,2) {10,11,11,5,10,5}\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 7)]

-- Part Two

solve2 :: Input -> Int
solve2 = sum . map (minimalSolution . linearSystem)

minimalSolution :: LinearSystem Variable Int -> Int
minimalSolution = minimum . map sum . solveLinearSystem

-- a variable in this system corresponds to the number of presses of a
-- particular button in the original problem
type Variable = Char

variables :: [Variable]
variables = ['A'..'Z']

-- The initial linear system has a constraint on button presses for each
-- slot, with all coefficients either 1 (if the button contributes the
-- a slot) or 0.
linearSystem :: Machine -> LinearSystem Variable Int
linearSystem (_, bs, levels) =
    [Map.fromList [(v, 1) | (v, b) <- zip variables bs, Set.member n b] :=: t |
        (n, t) <- Map.assocs levels]

-- All possible non-negative solutions of the linear system
solveLinearSystem :: LinearSystem Variable Int -> [Map Variable Int]
solveLinearSystem cs = solveBounded (upperBound cs) cs

-- maximum possible value for each variable:
-- Since all original equations have the form v1 + ... + vn = c
-- and variables have non-negative values, we know vi <= c.
upperBound :: LinearSystem Variable Int -> Map Variable Int
upperBound cs =
    Map.fromListWith min [(v, c) | vs :=: c <- cs, v <- Map.keys vs]

-- Reduce a linear system as much as possible and check that the values are
-- non-negative integers.  If there are unsolved equations, substitute each
-- possible value of the most commonly occurring variable and reduce again.
solveBounded ::
    Map Variable Int -> LinearSystem Variable Int -> [Map Variable Int]
solveBounded bounds eqns =
    case reduceLinearSystemNonNeg eqns of
        Nothing -> []
        Just (vs, unsolved_eqns)
          | null unsolved_eqns -> [vs]
          | otherwise ->
            [Map.union vs vs' |
                n <- [0..Map.findWithDefault 0 v bounds],
                vs' <- solveBounded bounds ((lhs :=: n):unsolved_eqns)]
              where
                v = mostCommonVar unsolved_eqns
                lhs = Map.singleton v 1

-- Reduce a linear system, requiring non-negative integral solutions
reduceLinearSystemNonNeg :: LinearSystem Variable Int ->
    Maybe (Map Variable Int, LinearSystem Variable Int)
reduceLinearSystemNonNeg eqns = do
    (vs, unsolved_eqns) <- reduceLinearSystem eqns
    nonneg_vs <- traverse divideNonNegative vs
    return (nonneg_vs, unsolved_eqns)

-- Check that the numbers divide evenly and produce a non-negative result
divideNonNegative :: (Int, Int) -> Maybe Int
divideNonNegative (a, d) = case divMod a d of
    (q, r)
      | r == 0 && q >= 0 -> Just q
      | otherwise -> Nothing

-- The most commonly occurring variable in a non-empty set of equations
mostCommonVar :: LinearSystem Variable a -> Variable
mostCommonVar eqns =
    fst $ maximumBy (comparing snd) $ Map.assocs $
        Map.unionsWith (+) [Map.map (const (1::Int)) lhs | lhs :=: _ <- eqns]

tests2 :: [(String, Int)]
tests2 = [(testInput, 33)]

main :: IO ()
main = do
    s <- readFile "input/10.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
