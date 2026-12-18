module Main where

import Core
import qualified Data.Map.Strict as Map
import Data.Map.Strict (Map)
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True _ = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Pretty‑print a solution
printSolution :: Maybe (Map Variable Int, Int) -> IO ()
printSolution Nothing = putStrLn "No feasible solution."
printSolution (Just (assign, val)) = do
  putStrLn $ "Optimal value = " ++ show val
  putStrLn "Assignments:"
  mapM_ (\(v,x) -> putStrLn $ "  " ++ v ++ " = " ++ show x) (Map.toList assign)

-- Test case 1: Maximize 3x + 5y subject to 2x + 3y <= 8, x,y >= 0
testCase1 :: IO ()
testCase1 = do
  let ilp = ILP
        { variables = ["x","y"]
        , constraints =
            [ LE (LinearExpr [("x",2),("y",3)] 0) 8
            , GE (LinearExpr [("x",1)] 0) 0   -- x >= 0
            , GE (LinearExpr [("y",1)] 0) 0   -- y >= 0
            ]
        , objective = Maximize (LinearExpr [("x",3),("y",5)] 0)
        }
      expected = Map.fromList [("x",1),("y",2)]
      expectedVal = 13
      result = solveILP ilp
  case result of
    Nothing -> assert False "Test 1: Expected a solution but got None."
    Just (assign,val) -> do
      assert (assign == expected) ("Test 1: Assignment mismatch. Got " ++ show assign)
      assert (val == expectedVal) ("Test 1: Objective value mismatch. Got " ++ show val)

-- Test case 2: Infeasible constraints (x + y <= 1, x >= 2)
testCase2 :: IO ()
testCase2 = do
  let ilp = ILP
        { variables = ["x","y"]
        , constraints =
            [ LE (LinearExpr [("x",1),("y",1)] 0) 1
            , GE (LinearExpr [("x",1)] 0) 2
            , GE (LinearExpr [("y",1)] 0) 0
            ]
        , objective = Minimize (LinearExpr [("x",1),("y",1)] 0)
        }
      result = solveILP ilp
  assert (result == Nothing) "Test 2: Expected infeasible (Nothing)."

-- Test case 3: Minimize 4a + 6b subject to a + 2b >= 7, a,b >=0
testCase3 :: IO ()
testCase3 = do
  let ilp = ILP
        { variables = ["a","b"]
        , constraints =
            [ GE (LinearExpr [("a",1),("b",2)] 0) 7
            , GE (LinearExpr [("a",1)] 0) 0
            , GE (LinearExpr [("b",1)] 0) 0
            ]
        , objective = Minimize (LinearExpr [("a",4),("b",6)] 0)
        }
      -- Optimal integer solution is a=1, b=3 (1+2*3=7) with value 4*1+6*3=22
      expected = Map.fromList [("a",1),("b",3)]
      expectedVal = 22
      result = solveILP ilp
  case result of
    Nothing -> assert False "Test 3: Expected a solution but got None."
    Just (assign,val) -> do
      assert (assign == expected) ("Test 3: Assignment mismatch. Got " ++ show assign)
      assert (val == expectedVal) ("Test 3: Objective value mismatch. Got " ++ show val)

main :: IO ()
main = do
  putStrLn "Running ILP solver tests..."
  testCase1
  testCase2
  testCase3
  putStrLn "All tests passed."
  -- Demonstration with a small production planning problem
  let prodILP = ILP
        { variables = ["ProdA","ProdB"]
        , constraints =
            [ LE (LinearExpr [("ProdA",2),("ProdB",1)] 0) 100   -- Machine hours
            , LE (LinearExpr [("ProdA",1),("ProdB",3)] 0) 120   -- Labor hours
            , GE (LinearExpr [("ProdA",1)] 0) 0                 -- non‑negative
            , GE (LinearExpr [("ProdB",1)] 0) 0
            ]
        , objective = Maximize (LinearExpr [("ProdA",40),("ProdB",30)] 0) -- profit
        }
  putStrLn "\nSolving example production planning ILP:"
  let sol = solveILP prodILP
  printSolution sol
  return ()
