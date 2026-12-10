module Main where

import Types
import Engine (linearRegression)
import Control.Monad (when)
import System.Exit (exitFailure)

-- | Simple assertion helper. Terminates the program with an error message if the condition is False.
assert :: Bool -> String -> IO ()
assert condition msg = when (not condition) $ do
  putStrLn $ "Assertion failed: " ++ msg
  exitFailure

-- | Run a suite of unit tests covering normal and edge cases.
runTests :: IO ()
runTests = do
  -- Test 1: perfect line y = 2x
  let pts1 = [Point 0 0, Point 1 2, Point 2 4]
  case linearRegression pts1 of
    Nothing -> assert False "Test 1: Expected a predictor, got Nothing"
    Just pred1 -> do
      let yAt3 = predict pred1 3
      assert (abs (yAt3 - 6) < 1e-9) "Test 1: Prediction at x=3 should be 6"

  -- Test 2: horizontal line y = 5
  let pts2 = [Point (-1) 5, Point 0 5, Point 2 5]
  case linearRegression pts2 of
    Nothing -> assert False "Test 2: Expected a predictor, got Nothing"
    Just pred2 -> do
      let yAt10 = predict pred2 10
      assert (abs (yAt10 - 5) < 1e-9) "Test 2: Prediction at x=10 should be 5"

  -- Test 3: insufficient points (empty list)
  let pts3 = [] :: [Point]
  assert (linearRegression pts3 == Nothing) "Test 3: Empty input should yield Nothing"

  -- Test 4: single point (regression undefined)
  let pts4 = [Point 1 1]
  assert (linearRegression pts4 == Nothing) "Test 4: Single point should yield Nothing"

  -- Test 5: vertical line (all x equal) – undefined slope
  let pts5 = [Point 2 1, Point 2 3, Point 2 5]
  assert (linearRegression pts5 == Nothing) "Test 5: Vertical line should yield Nothing"

  putStrLn "All tests passed."

-- | Demonstration driver: runs the tests and shows a sample prediction.
main :: IO ()
main = do
  runTests
  -- Demo: predict using a regression on noisy data.
  let noisy = [ Point 0 0.1
              , Point 1 2.0
              , Point 2 3.9
              , Point 3 6.2
              , Point 4 8.1
              ]
  case linearRegression noisy of
    Nothing -> putStrLn "Could not compute predictor for demo data."
    Just pred -> do
      putStrLn "Demo predictor (approx. y = 2x):"
      mapM_ (\x -> putStrLn $ "x = " ++ show x ++ ", ŷ = " ++ show (predict pred x))
            [0..5]
