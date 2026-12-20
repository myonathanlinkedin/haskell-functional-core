module Main where

import Prelude
import Core
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Test 1: basic insertion and entropy on a tiny uniform distribution
testUniform :: IO ()
testUniform = do
  let fs0 = emptyFilterSketch 5 10 3   -- high threshold, never promotes
      items = [1,2,3,4]                -- each appears once
      fs = foldl' insertFS fs0 items
      est = entropyFS fs
      exact = exactEntropy (zip items (repeat 1))
  assert (abs (est - exact) < 1e-6) "Uniform entropy mismatch"

-- Test 2: heavy item promotion
testHeavy :: IO ()
testHeavy = do
  let thresh = 3
      fs0 = emptyFilterSketch thresh 10 3
      items = replicate 5 42 ++ [1,2,3]   -- 42 appears 5 times, others once
      fs = foldl' insertFS fs0 items
  assert (Map.member 42 (fsHeavy fs)) "Heavy item not promoted"
  assert (Map.findWithDefault 0 42 (fsHeavy fs) >= thresh) "Heavy count too low"
  let est = entropyFS fs
      exact = exactEntropy (Map.toList (Map.fromListWith (+) [(x,1) | x <- items]))
  assert (abs (est - exact) < 0.1) "Entropy with heavy item too inaccurate"

-- Test 3: empty sketch entropy should be zero
testEmpty :: IO ()
testEmpty = do
  let fs = emptyFilterSketch 5 10 3
  assert (entropyFS fs == 0.0) "Empty sketch entropy not zero"

-- Test 4: large uniform stream (stress test for sketch accuracy)
testLargeUniform :: IO ()
testLargeUniform = do
  let n = 10000
      uniq = 100
      items = concatMap (replicate (n `div` uniq)) [1..uniq]
      fs = foldl' insertFS (emptyFilterSketch 1000 200 5) items
      est = entropyFS fs
      exact = exactEntropy (zip [1..uniq] (replicate uniq (n `div` uniq)))
  assert (abs (est - exact) < 0.2) "Large uniform entropy too inaccurate"

main :: IO ()
main = do
  putStrLn "Running FilterSketch unit tests..."
  testUniform
  putStrLn "  testUniform passed."
  testHeavy
  putStrLn "  testHeavy passed."
  testEmpty
  putStrLn "  testEmpty passed."
  testLargeUniform
  putStrLn "  testLargeUniform passed."
  putStrLn "All tests passed."
