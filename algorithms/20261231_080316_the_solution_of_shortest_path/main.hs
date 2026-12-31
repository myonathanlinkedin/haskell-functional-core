module Main (main) where

import Core
import Data.Map (Map)
import qualified Data.Map as M
import Data.List (sort)

-- Unit tests
testDijkstraSimple :: Bool
testDijkstraSimple =
  let edges = [Edge 0 1 4, Edge 0 2 1, Edge 2 1 2, Edge 1 3 1, Edge 2 3 5]
      (dists, _) = dijkstra 0 edges
      in M.findWithDefault (-1) 3 dists == 4 && M.findWithDefault (-1) 1 dists == 3

testDijkstraDisconnected :: Bool
testDijkstraDisconnected =
  let edges = [Edge 0 1 5]
      (dists, _) = dijkstra 0 edges
      in M.notMember 2 dists

testTopoSortValid :: Bool
testTopoSortValid =
  let edges = [Edge 0 1, Edge 0 2, Edge 1 3, Edge 2 3]
      result = topologicalOrder edges
      in case result of
           Nothing -> False
           Just topo -> length topo == 4 && all (\n -> n `elem` [0,1,2,3]) topo

testTopoSortCycle :: Bool
testTopoSortCycle =
  let edges = [Edge 0 1, Edge 1 2, Edge 2 0]
      in topologicalOrder edges == Nothing

testCriticalPathSimple :: Bool
testCriticalPathSimple =
  let edges = [Edge 0 1 3, Edge 0 2 4, Edge 1 3 2, Edge 2 3 1]
      result = criticalPath edges
      in case result of
           Nothing -> False
           Just (len, path) -> len == 5 && head path == 0 && last path == 3

testCriticalPathSingle :: Bool
testCriticalPathSingle =
  let edges = [Edge 0 1 7]
      result = criticalPath edges
      in case result of
           Nothing -> False
           Just (len, path) -> len == 7 && path == [0, 1]

testCriticalPathCycle :: Bool
testCriticalPathCycle =
  let edges = [Edge 0 1 1, Edge 1 0 1]
      in criticalPath edges == Nothing

main :: IO ()
main = do
  putStrLn "Running unit tests..."
  let tests = [("dijkstraSimple", testDijkstraSimple),
               ("dijkstraDisconnected", testDijkstraDisconnected),
               ("topoSortValid", testTopoSortValid),
               ("topoSortCycle", testTopoSortCycle),
               ("criticalPathSimple", testCriticalPathSimple),
               ("criticalPathSingle", testCriticalPathSingle),
               ("criticalPathCycle", testCriticalPathCycle)]
      passed = filter (\(_, r) -> r) tests
      failed = filter (\(_, r) -> not r) tests
  mapM_ (\(name, _) -> putStrLn $ "  PASS: " ++ name) passed
  mapM_ (\(name, _) -> putStrLn $ "  FAIL: " ++ name) failed
  putStrLn $ "Total: " ++ show (length tests) ++ ", Passed: " ++ show (length passed) ++ ", Failed: " ++ show (length failed)
  if null failed
    then putStrLn "All tests passed."
    else putStrLn "Some tests failed."
