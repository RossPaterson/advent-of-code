-- | Solving systems of linear equations
module LinearSystem (
    LinearSystem, Equation(..),
    reduceLinearSystem
    ) where

import Geometry

import Data.Either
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

-- | Attempt to reduce the linear system to assignments for variables
-- whose values are uniquely determined (expressed as a ratio between a
-- value and an `Int`) plus linearly independent equations constraining the
-- remaining variables.  Returns 'Nothing' is teh system is inconsistent.
reduceLinearSystem :: (Ord v, NormedSpace c) =>
    LinearSystem v c -> Maybe (Map v (c, Int), LinearSystem v c)
reduceLinearSystem eqns = do
    norm_eqns <- normalizeEquations eqns
    reduced_eqns <- elimVariable [] norm_eqns
    return (extractSolved reduced_eqns)

-- establish the invariant
normalizeEquations :: (NormedSpace c) => [Equation v c] -> Maybe [Equation v c]
normalizeEquations eqns
  | any unsatisfiable non_zeroes = Nothing
  | otherwise = Just [eqn | eqn@(m :=: _) <- eqns, not (Map.null m)]
  where
    non_zeroes = [Map.filter (/= 0) m :=: c | m :=: c <- eqns]

-- an equation with an empty left side and a non-zero right side is
-- unsatisfiable
unsatisfiable :: (NormedSpace c) => Equation v c -> Bool
unsatisfiable (m :=: c) = Map.null m && c /= zero

-- extract uniquely determined variables
extractSolved :: (Ord v) =>
    [Equation v c] -> (Map v (c, Int), LinearSystem v c)
extractSolved eqns = (Map.fromList vals, rest)
  where
    (vals, rest) =
        partitionEithers [
            if Map.size m == 1 then Left (solved eqn) else Right eqn |
                eqn@(m :=: _) <- eqns]

-- Convert an equation for a single variable into an assignment
solved :: (Ord v) => Equation v c -> (v, (c, Int))
solved (m :=: c) = (v, (c, a))
  where
    (v, a) = Map.findMin m

-- Eliminate a variable constrained by the first equation from all
-- other constraints, removing any constraints that become trivial.
elimVariable :: (Ord v, NormedSpace c) =>
    [Equation v c] -> [Equation v c] -> Maybe (LinearSystem v c)
elimVariable done [] = Just done
elimVariable done (c:cs) = do
    done' <- normalizeEquations (map (eliminate c) done)
    cs' <- normalizeEquations (map (eliminate c) cs)
    elimVariable (c:done') cs'

-- Form a linear combination of the two constraints that has a zero
-- coefficient for a selected variable (the pivot) that is constrained
-- by the first equation.
eliminate :: (Ord v, NormedSpace c) =>
    Equation v c -> Equation v c -> Equation v c
eliminate p@(pm :=: _) e@(em :=: _) =
    case Map.lookup v em of
        Nothing -> e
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
    Equation v c -> Equation v c -> Equation v c
addEquation (m1 :=: c1) (m2 :=: c2) =
    Map.filter (/= 0) (Map.unionWith (+) m1 m2) :=: c1 .+. c2
