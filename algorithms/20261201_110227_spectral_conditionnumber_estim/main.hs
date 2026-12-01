module Main where

import Prelude
import Core (SparseMatrix, conditionNumber)

-- Helper to compare floating point numbers within tolerance.
approxEqual :: Double -> Double -> Double -> Bool
approxEqual eps x y = abs (x - y) <= eps

-- Test cases: (description, matrix, expected condition number)
testCases :: [(String, SparseMatrix, Double)]
testCases =
  [ ("Identity 3x3", identity 3, 1.0)
  , ("Diagonal 1,2,5", diagonal [1.0,2.0,5.0], 5.0)
  , ("Singular matrix", singularMatrix, 1/0)  -- Expect Infinity.
  ]

-- Identity matrix as sparse.
identity :: Int -> SparseMatrix
identity n = [ [(i,1.0)] | i <- [0..n-1] ]

-- Diagonal matrix from list of diagonal entries.
diagonal :: [Double] -> SparseMatrix
diagonal vals = [ [(i, v)] | (i, v) <- zip [0..] vals ]

-- A simple singular 2x2 matrix (second row zero).
singularMatrix :: SparseMatrix
singularMatrix = [ [(0,1.0)], [] ]

runTests :: IO ()
runTests = do
  let eps = 1e-6
  results <- mapM (runTest eps) testCases
  let passed = and results
  if passed
    then putStrLn "All tests passed."
    else putStrLn "Some tests failed."

runTest :: Double -> (String, SparseMatrix, Double) -> IO Bool
runTest eps (desc, mat, expected) = do
  let est = conditionNumber mat 30
      ok = if isInfinite expected
              then isInfinite est
              else approxEqual eps est expected
  putStrLn $ desc ++ ": " ++ (if ok then "PASS" else "FAIL")
  if not ok
    then putStrLn $ "  Expected: " ++ show expected ++ ", Got: " ++ show est
    else return ()
  return ok

main :: IO ()
main = runTests
