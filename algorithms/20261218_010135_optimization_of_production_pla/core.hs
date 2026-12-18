module Core where

import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import Data.List (foldl')
import Data.Maybe (isJust, fromJust)

-- | Variable identifier
type Variable = String

-- | Linear expression: sum (coeff * var) + constant
data LinearExpr = LinearExpr [(Variable, Int)] Int
  deriving (Show, Eq)

-- | Constraints: <= , >= , ==
data Constraint
  = LE LinearExpr Int   -- ^ expr <= bound
  | GE LinearExpr Int   -- ^ expr >= bound
  | EQ LinearExpr Int   -- ^ expr == bound
  deriving (Show, Eq)

-- | Objective direction
data Objective = Maximize LinearExpr | Minimize LinearExpr
  deriving (Show, Eq)

-- | Integer Linear Program definition
data ILP = ILP
  { variables   :: [Variable]
  , constraints :: [Constraint]
  , objective   :: Objective
  } deriving (Show, Eq)

-- | Upper bound for variable enumeration (adjustable for larger problems)
maxVarBound :: Int
maxVarBound = 20

-- Evaluate a linear expression under a given assignment
evalExpr :: Map Variable Int -> LinearExpr -> Int
evalExpr env (LinearExpr terms const) =
  const + foldl' (\acc (v,c) -> acc + c * Map.findWithDefault 0 v env) 0 terms

-- Check if a full assignment satisfies a constraint
satisfies :: Map Variable Int -> Constraint -> Bool
satisfies env (LE expr bound) = evalExpr env expr <= bound
satisfies env (GE expr bound) = evalExpr env expr >= bound
satisfies env (EQ expr bound) = evalExpr env expr == bound

-- Check if a (possibly partial) assignment can still satisfy a constraint.
-- Unassigned variables are assumed to take values in [0, maxVarBound].
feasiblePartial :: Map Variable Int -> [Variable] -> Constraint -> Bool
feasiblePartial env unassigned (LE expr bound) =
  let minVal = evalExpr env expr               -- unassigned vars = 0
      maxVal = evalExpr (Map.union env maxAssign) expr
      maxAssign = Map.fromList [(v, maxVarBound) | v <- unassigned]
  in minVal <= bound && maxVal >= bound
feasiblePartial env unassigned (GE expr bound) =
  let minVal = evalExpr env expr
      maxVal = evalExpr (Map.union env maxAssign) expr
      maxAssign = Map.fromList [(v, maxVarBound) | v <- unassigned]
  in maxVal >= bound && minVal <= bound
feasiblePartial env unassigned (EQ expr bound) =
  let minVal = evalExpr env expr
      maxVal = evalExpr (Map.union env maxAssign) expr
      maxAssign = Map.fromList [(v, maxVarBound) | v <- unassigned]
  in minVal <= bound && maxVal >= bound

-- Compute objective value for a full assignment
objectiveValue :: Map Variable Int -> Objective -> Int
objectiveValue env (Maximize expr) = evalExpr env expr
objectiveValue env (Minimize expr) = evalExpr env expr

-- Compare two objective values according to direction
better :: Objective -> Int -> Int -> Bool
better (Maximize _) new old = new > old
better (Minimize _) new old = new < old

-- Branch‑and‑bound search
search :: [Variable]                 -- ^ remaining variables
       -> Map Variable Int          -- ^ current partial assignment
       -> ILP
       -> Maybe (Map Variable Int, Int) -- ^ best solution found so far
       -> Maybe (Map Variable Int, Int)
search [] env ilp bestSoFar =
  if all (satisfies env) (constraints ilp)
    then let val = objectiveValue env (objective ilp)
          in case bestSoFar of
               Nothing -> Just (env, val)
               Just (_, bestVal) ->
                 if better (objective ilp) val bestVal
                    then Just (env, val)
                    else bestSoFar
    else bestSoFar
search (v:vs) env ilp bestSoFar =
  let tryVal val acc =
        let env' = Map.insert v val env
            feasible = all (feasiblePartial env' vs) (constraints ilp)
        in if feasible
              then search vs env' ilp acc
              else acc
  in foldl' (\acc val -> tryVal val acc) bestSoFar [0..maxVarBound]

-- | Solve an ILP. Returns the optimal assignment and its objective value, if any.
solveILP :: ILP -> Maybe (Map Variable Int, Int)
solveILP ilp = search (variables ilp) Map.empty ilp Nothing
