module Main where

import Core
import qualified Data.Set as Set
import Data.Set (Set)
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True _   = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Test graphs
g1 :: Graph
g1 = mkGraph [(1,2),(2,3),(3,4)]

g2 :: Graph
g2 = mkGraph [(1,2),(2,4),(4,5)]

g3 :: Graph   -- g1 plus an isolated vertex 6
g3 = Graph (Set.insert 6 (vertices g1)) (edges g1)

-- Parameter set for restricted distance
paramSet :: Set Vertex
paramSet = Set.fromList [1,2,3]

runTests :: IO ()
runTests = do
  -- Strong distance tests
  assert (strongDistance g1 g2 == 4) "strongDistance g1 g2 should be 4"
  assert (strongDistance g1 g1 == 0) "strongDistance g1 g1 should be 0"

  -- Weak distance tests
  assert (weakDistance g1 g2 == 4) "weakDistance g1 g2 should be 4"
  assert (weakDistance g1 g3 == 0) "weakDistance g1 g3 should be 0 (isolated vertex ignored)"

  -- Bounded distance tests
  assert (strongDistanceBounded 3 g1 g2 == Nothing) "Bounded strong distance >3 should be Nothing"
  assert (strongDistanceBounded 5 g1 g2 == Just 4) "Bounded strong distance <=5 should be Just 4"

  -- Parameterised distance tests
  let (sd, wd) = distanceOnParam paramSet g1 g2
  assert (sd == 2) "Parametrised strong distance should be 2"
  assert (wd == 2) "Parametrised weak distance should be 2"

  putStrLn "All tests passed."

main :: IO ()
main = runTests
