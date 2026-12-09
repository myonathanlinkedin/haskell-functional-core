module Main where

import Core
import System.Random (mkStdGen)
import Control.Exception (evaluate)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True _  = return ()
assert False msg = error ("Assertion failed: " ++ msg)

-- Test Euclidean distance
testDistance :: IO ()
testDistance = do
  let d = distance (0,0) (3,4)
  assert (abs (d - 5) < 1e-9) "distance test"

-- Test steering respects step size
testSteer :: IO ()
testSteer = do
  let cs = ConfigSpace 0 10 0 10 []
      from = (0,0)
      to   = (6,8)   -- distance 10
      eta  = 3.0
      qNew = steer cs from to eta
  assert (abs (distance from qNew - eta) < 1e-9) "steer step size"

-- Test collision detection with a single rectangle
testCollision :: IO ()
testCollision = do
  let rect = Rect 2 4 2 4
      cs = ConfigSpace 0 10 0 10 [rect]
      pInside = (3,3)
      pOutside = (5,5)
  assert (collisionPoint cs pInside) "point inside obstacle"
  assert (not (collisionPoint cs pOutside)) "point outside obstacle"
  assert (not (collisionFree cs (0,0) (1,1))) "clear segment"
  assert (not (collisionFree cs (0,0) (3,3))) "blocked segment"

-- Test RRT* on an empty space (should connect start to goal)
testRRTStar :: IO ()
testRRTStar = do
  let cs = ConfigSpace 0 10 0 10 []
      start = (0,0)
      goal  = (9,9)
      eta = 1.0
      radius = 2.0
      maxIter = 500
      gen = mkStdGen 42
      tree = rrtStar cs start goal eta radius maxIter gen
      goalNode = filter (\n -> distance (point n) goal < eta) tree
  assert (not (null goalNode)) "RRT* should reach near goal"

main :: IO ()
main = do
  testDistance
  testSteer
  testCollision
  testRRTStar
  putStrLn "All tests passed."
