module Main where

import Core
import System.Exit (exitFailure)

-- Simple assertion helper
assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual msg expected actual =
  if expected == actual
    then return ()
    else do
      putStrLn $ "Assertion failed: " ++ msg
      putStrLn $ "  Expected: " ++ show expected
      putStrLn $ "  Actual:   " ++ show actual
      exitFailure

-- Test 1: Simple monochrome triangle, no deletions
test1 :: IO ()
test1 = do
  let n = 3
      edges = [(1,2,1),(2,3,1),(3,1,1)]
      (clusters, deleted) = clusterGraph n edges
  assertEqual "test1 deleted" [] deleted
  -- All nodes connected, single cluster (order may vary)
  assertEqual "test1 clusters count" 1 (length clusters)
  assertEqual "test1 cluster members" (Set.fromList [1,2,3]) (Set.fromList (head clusters))

-- Test 2: Two colors, conflict node 2 should be deleted
test2 :: IO ()
test2 = do
  let n = 4
      edges = [(1,2,1),(2,3,2),(3,4,2)]
      (clusters, deleted) = clusterGraph n edges
  assertEqual "test2 deleted" [2] (Set.toList (Set.fromList deleted))
  -- Remaining nodes 1,3,4 form a single component of color 2 (1 is isolated)
  let expectedClusters = map Set.fromList [[1],[3,4]]
  assertEqual "test2 clusters count" 2 (length clusters)
  assertEqual "test2 clusters members"
    (Set.fromList expectedClusters)
    (Set.fromList (map Set.fromList clusters))

-- Test 3: Isolated nodes only
test3 :: IO ()
test3 = do
  let n = 3
      edges = []
      (clusters, deleted) = clusterGraph n edges
  assertEqual "test3 deleted" [] deleted
  assertEqual "test3 clusters count" 3 (length clusters)
  let expected = map (:[]) [1,2,3]
  assertEqual "test3 clusters members" (Set.fromList expected) (Set.fromList clusters)

-- Test 4: Node with multiple incident colors gets deleted
test4 :: IO ()
test4 = do
  let n = 5
      edges = [(1,2,1),(2,3,2),(2,4,1),(4,5,1)]
      (clusters, deleted) = clusterGraph n edges
  assertEqual "test4 deleted" [2] (Set.toList (Set.fromList deleted))
  let expectedClusters = map Set.fromList [[1],[3],[4,5]]
  assertEqual "test4 clusters count" 3 (length clusters)
  assertEqual "test4 clusters members"
    (Set.fromList expectedClusters)
    (Set.fromList (map Set.fromList clusters))

main :: IO ()
main = do
  test1
  test2
  test3
  test4
  putStrLn "All tests passed."
