-- | Solving systems of linear equations
module LinearSystem (
    LinearSystem, Equation(..),
    reduceLinearSystem
    ) where

import Geometry

import Data.Either
import Data.Maybe
import Data.Map (Map)
import qualified Data.Map as Map

infix 4 :=:

-- | A system of linear equations
type LinearSystem v c = [Equation v c]

-- | A constraint in the form of a linear equation.
-- The map gives coefficients for variables (zeroes can be omitted).
data Equation v c = Map v Int :=: c
    deriving (Eq, Ord, Read, Show)

-- Invariant: the map is non-empty and all coefficients are non-zero.

-- | Reduce the linear system to assignments for variables whose values
-- are uniquely determined (expressed as a ratio between a value and an
-- `Int`) plus linearly independent equations constraining the remaining
-- variables.
reduceLinearSystem :: (Ord v, NormedSpace c) =>
    LinearSystem v c -> (Map v (c, Int), LinearSystem v c)
reduceLinearSystem eqns = (Map.fromList vals, rest)
  where
    (vals, rest) =
        partitionEithers [
            if Map.size m == 1 then Left (solved eqn) else Right eqn |
                eqn@(m :=: _) <- elimVariable [] eqns']
    -- establish the invariant
    eqns' = [m' :=: c |
        m :=: c <- eqns, let m' = Map.filter (/= 0) m, not (Map.null m')]

-- Convert an equation for a single variable into an assignment
solved :: (Ord v, NormedSpace c) => Equation v c -> (v, (c, Int))
solved (m :=: c) = (v, (c, a))
  where
    (v, a) = Map.findMin m

-- Eliminate a variable constrained by the first equation from all
-- other constraints, removing any constraints that become trivial.
elimVariable :: (Ord v, NormedSpace c) =>
    [Equation v c] -> [Equation v c] -> LinearSystem v c
elimVariable done [] = done
elimVariable done (c:cs) =
    elimVariable (c:mapMaybe (eliminate c) done) (mapMaybe (eliminate c) cs)

-- Form a linear combination of the two constraints that has a zero
-- coefficient for a selected variable (the pivot) that is constrained
-- by the first equation.
eliminate :: (Ord v, NormedSpace c) =>
    Equation v c -> Equation v c -> Maybe (Equation v c)
eliminate p@(pm :=: _) e@(em :=: _) =
    case Map.lookup v em of
        Nothing -> Just e
        Just ev ->
            addEquation
                (scaleEquation (pv `div` f) e)
                (scaleEquation (- ev `div` f) p)
          where
            f = gcd pv ev
  where
    -- choose any variable with a non-zero coefficient as the pivot
    (v, pv) = Map.findMin pm

scaleEquation :: (NormedSpace c) => Int -> Equation v c -> Equation v c
scaleEquation n (m :=: c) = Map.map (n*) m :=: n*. c

addEquation :: (Ord v, NormedSpace c) =>
    Equation v c -> Equation v c -> Maybe (Equation v c)
addEquation (m1 :=: c1) (m2 :=: c2)
  | Map.null m = if c == zero then Nothing else error "inconsistent system"
  | otherwise = Just (m :=: c)
  where
    m = Map.filter (/= 0) (Map.unionWith (+) m1 m2)
    c = c1 .+. c2
