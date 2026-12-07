module Main where

import Core
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)

assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("FAIL: " ++ msg) >> exitFailure

testShortestPath :: IO ()
testShortestPath = do
  let g = Map.fromList
            [ (1, [(2,1),(3,4)])
            , (2, [(3,2),(4,5)])
            , (3, [(4,1)])
            , (4, [])
            ]
  assert (shortestPathLength g 1 4 == Just 4) "Shortest distance 1→4"
  case shortestPath g 1 4 of
    Just (d,p) -> do
      assert (d == 4) "Path length 1→4"
      assert (p == [1,2,3,4]) "Path vertices 1→4"
    Nothing -> assert False "Path reconstruction failed"
  assert (shortestPathLength g 4 1 == Nothing) "No path 4→1"

testCriticalPath :: IO ()
testCriticalPath = do
  let dag = Map.fromList
            [ (1, [(2,3),(3,2)])
            , (2, [(4,2)])
            , (3, [(4,4)])
            , (4, [])
            ]
  case criticalPath dag of
    Just (dur, crit) -> do
      assert (dur == 6) "Critical path duration"
      assert (crit == [1,3,4]) "Critical vertices"
    Nothing -> assert False "Critical path computation failed"

testTopologicalCycle :: IO ()
testTopologicalCycle = do
  let cyc = Map.fromList [(1,[(2,1)]),(2,[(1,1)])]
  assert (topologicalOrder cyc == Nothing) "Cycle detection"

main :: IO ()
main = do
  testShortestPath
  testCriticalPath
  testTopologicalCycle
  putStrLn "All tests passed."
