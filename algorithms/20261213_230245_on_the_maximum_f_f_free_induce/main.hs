module Main where

import Core
import qualified Data.Set as S
import System.Exit (exitFailure)

-- Simple assertion helper.
assert :: Bool -> String -> IO ()
assert True _ = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Test graphs.
c5 :: Graph
c5 = fromEdgeList 5 [(0,1),(1,2),(2,3),(3,4),(4,0)]

k4 :: Graph
k4 = fromEdgeList 4 [(i,j) | i <- [0..3], j <- [i+1..3]]

trianglePlusLeaf :: Graph
trianglePlusLeaf = fromEdgeList 4 [(0,1),(1,2),(0,2),(2,3)]

runTests :: IO ()
runTests = do
    -- C5 is triangle‑free, so maximum should be all 5 vertices.
    let res1 = maximumTriangleFreeInducedSubgraph c5
    assert (S.size res1 == 5) "C5 full size"

    -- K4 contains triangles; max triangle‑free induced subgraph size is 2.
    let res2 = maximumTriangleFreeInducedSubgraph k4
    assert (S.size res2 == 2) "K4 size 2"

    -- Triangle plus leaf: best is either the leaf + one vertex of triangle (size 2) or two non‑adjacent vertices (size 2).
    let res3 = maximumTriangleFreeInducedSubgraph trianglePlusLeaf
    assert (S.size res3 == 2) "Triangle+leaf size 2"

    -- Clique detection.
    assert (hasClique k4 4) "K4 has 4‑clique"
    assert (not (hasClique k4 5)) "K4 no 5‑clique"
    assert (hasClique c5 3 == False) "C5 no triangle"

    putStrLn "All tests passed."

main :: IO ()
main = runTests
