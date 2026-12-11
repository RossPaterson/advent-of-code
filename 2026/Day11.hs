module Main where

import Parser
import Utilities

import Control.Applicative
import Data.List
import Data.Maybe

-- Input processing

type Input = [Instruction]
data Instruction = Assignment Expr (Maybe Condition)
    deriving (Show)
data Expr = Add Int | SubtractFrom Int
    deriving (Show)
data Condition = LessThan Int | GreaterThan Int
    deriving (Show)

parse :: String -> Input
parse = map (runParser instruction) . lines
  where
    instruction =
        Assignment <$ string "acc = " <*> expr <*> opt_condition
    opt_condition = optional (string " if acc " *> condition)
    expr =
        Add <$ string "acc + " <*> int <|>
        SubtractFrom <$> int <* string " - acc"
    condition =
        LessThan <$ string "< " <*> int <|>
        GreaterThan <$ string "> " <*> int

-- Part One

-- Execute an instruction on an accumulator value
execute :: Int -> Instruction -> Int
execute acc (Assignment expr cond)
  | evalOptCond acc cond = evalExpr acc expr
  | otherwise = acc

evalOptCond :: Int -> Maybe Condition -> Bool
evalOptCond n = maybe True (evalCond n)

evalCond :: Int -> Condition -> Bool
evalCond n (LessThan v) = n < v
evalCond n (GreaterThan v) = n > v

evalExpr :: Int -> Expr -> Int
evalExpr n (Add v) = n + v
evalExpr n (SubtractFrom v) = v - n

solve1 :: Input -> Int
solve1 = foldl execute 2026

testInput :: String
testInput = "\
    \acc = acc + 48 if acc < 460\n\
    \acc = 1538 - acc\n\
    \acc = 2109 - acc if acc > 1055\n\
    \acc = acc + 513\n\
    \acc = acc + -8 if acc > 1554\n\
    \acc = 3937 - acc\n\
    \acc = 4773 - acc if acc > 2385\n\
    \acc = acc + 1 if acc > 2380\n\
    \acc = 4765 - acc if acc < 2382\n\
    \acc = acc + -1 if acc < 2384\n\
    \acc = 4769 - acc if acc < 2385\n\
    \acc = acc + -359\n\
    \"

tests1 :: [(String, Int)]
tests1 = [(testInput, 3545)]

-- Part Two

-- Contiguous ranges of ints
-- invariant: lo <= hi
data Range = Range !Int !Int
    deriving (Eq, Ord, Show)

singletonRange :: Int -> Range
singletonRange n = Range n n

-- Try to construct a range, failing if the invariant does not hold
range :: Int -> Int -> Maybe Range
range lo hi
  | lo <= hi = Just (Range lo hi)
  | otherwise = Nothing

-- Number of elements in a range
rangeSize :: Range -> Int
rangeSize (Range lo hi) = hi - lo + 1

-- Merge a list of ranges
mergeRanges :: [Range] -> [Range]
mergeRanges rs = case sort rs of
    [] -> []
    Range lo hi:rs' -> mergeRangesAux lo hi rs'

mergeRangesAux :: Int -> Int -> [Range] -> [Range]
mergeRangesAux lo hi [] = [Range lo hi]
mergeRangesAux lo1 hi1 (Range lo2 hi2:rs)
  | hi1+1 >= lo2 = mergeRangesAux lo1 (max hi1 hi2) rs
  | otherwise = Range lo1 hi1:mergeRangesAux lo2 hi2 rs

-- Reverse exesution of an instruction on a list of ranges of outputs
reverseExecuteAll :: Instruction -> [Range] -> [Range]
reverseExecuteAll instr =
    mergeRanges . concatMap (reverseExecute instr)

-- Reverse exesution of an instruction on a range of outputs
reverseExecute :: Instruction -> Range -> [Range]
reverseExecute (Assignment expr Nothing) r = [reverseEvalExpr expr r]
reverseExecute (Assignment expr (Just cond)) r =
    maybeToList (restrict cond (reverseEvalExpr expr r)) ++
    maybeToList (exclude cond r)

-- Restrict a range to values satisying the condition
restrict :: Condition -> Range -> Maybe Range
restrict (LessThan v) (Range lo hi) = range lo (min hi (v-1))
restrict (GreaterThan v) (Range lo hi) = range (max lo (v+1)) hi

-- Exclude values satisying the condition from a range
exclude :: Condition -> Range -> Maybe Range
exclude (LessThan v) (Range lo hi) = range (max lo v) hi
exclude (GreaterThan v) (Range lo hi) = range lo (min hi v)

-- Reverse exesution of an expression on a range of outputs
reverseEvalExpr :: Expr -> Range -> Range
reverseEvalExpr (Add v) (Range lo hi) = Range (lo-v) (hi-v)
reverseEvalExpr (SubtractFrom v) (Range lo hi) = Range (v-hi) (v-lo)

solve2 :: Input -> Int
solve2 = sum . map rangeSize . foldr reverseExecuteAll [singletonRange 2026]

tests2 :: [(String, Int)]
tests2 = [(testInput, 40)]

main :: IO ()
main = do
    s <- readFile "input/11.txt"
    let input = parse s
    putStr (unlines (failures "solve1" (solve1 . parse) tests1))
    print (solve1 input)
    putStr (unlines (failures "solve2" (solve2 . parse) tests2))
    print (solve2 input)
