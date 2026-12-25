module Main where

import Core
import System.Exit (exitFailure, exitSuccess)
import Data.List (sort)

data TestResult = Pass | Fail String

runTest :: String -> IO TestResult -> IO TestResult
runTest name action = do
  result <- action
  case result of
    Pass -> putStrLn $ "[PASS] " ++ name
    Fail msg -> putStrLn $ "[FAIL] " ++ name ++ ": " ++ msg
  return result

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO TestResult
assertEqual label expected actual =
  if expected == actual
    then return Pass
    else return $ Fail $ label ++ " expected " ++ show expected ++ " but got " ++ show actual

assertBool :: String -> Bool -> IO TestResult
assertBool label cond =
  if cond
    then return Pass
    else return $ Fail $ label ++ " condition failed"

sortByNode :: [(Node, Double)] -> [(Node, Double)]
sortByNode = sort

tests :: [IO TestResult]
tests =
  [ runTest "Empty graph" $ do
      let edges = [] :: Graph
          res = sortByNode $ dijkstra edges 1
      assertEqual "Empty graph distances" [] res

  , runTest "Single node with self-loop" $ do
      let edges = [(1,1,0)] :: Graph
          res = sortByNode $ dijkstra edges 1
      assertEqual "Single node distances" [(1,0)] res

  , runTest "Two nodes one edge" $ do
      let edges = [(1,2,5)] :: Graph
          res = sortByNode $ dijkstra edges 1
      assertEqual "Two nodes distances" [(1,0),(2,5)] res

  , runTest "Noise addition cycles" $ do
      let edges = [(1,2,5),(2,3,2),(3,4,1)] :: Graph
          noises = [1,2] :: [Double]
          noisyEdges = addNoise noises edges
          res = sortByNode $ dijkstra noisyEdges 1
      assertEqual "Noise addition distances" [(1,0),(2,6),(3,8),(4,9)] res

  , runTest "Shortest path with noise" $ do
      let edges = [(1,2,5),(2,3,2),(1,3,10)] :: Graph
          noises = [1, -1, 0] :: [Double]
          noisyEdges = addNoise noises edges
          res = sortByNode $ dijkstra noisyEdges 1
      assertEqual "Shortest path with noise" [(1,0),(2,6),(3,7)] res

  , runTest "Unreachable source" $ do
      let edges = [(1,2,5)] :: Graph
          res = sortByNode $ dijkstra edges 3
      assertEqual "Unreachable source" [] res
  ]

main :: IO ()
main = do
  results <- sequence tests
  let failures = [msg | Fail msg <- results]
  if null failures
    then exitSuccess
    else do
      putStrLn $ show (length failures) ++ " test(s) failed."
      exitFailure
