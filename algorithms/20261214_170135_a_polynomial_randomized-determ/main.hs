module Main where

import Core
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True _ = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Generate all edges of a complete graph on n vertices
completeEdges :: Int -> [Edge]
completeEdges n = [(i, j) | i <- [0 .. n-1], j <- [i+1 .. n-1]]

-- Apply a permutation to a vertex identifier
permuteVertex :: [Int] -> Vertex -> Vertex
permuteVertex perm v = perm !! v

-- Apply a permutation to an entire edge list
permuteEdges :: [Int] -> [Edge] -> [Edge]
permuteEdges perm = map (\(u,v) -> let pu = permuteVertex perm u
                                       pv = permuteVertex perm v
                                   in if pu <= pv then (pu,pv) else (pv,pu))

-- Test 1: Identical graphs produce identical fingerprints
testIdentical :: IO ()
testIdentical = do
    let n = 6
        edges = [(0,1),(0,2),(1,3),(4,5)]
        fp1 = graphFromEdges n edges
        fp2 = graphFromEdges n edges
    assert (fingerprintValue fp1 == fingerprintValue fp2) "Identical graphs differ"
    assert (areIsomorphic fp1 fp2) "Identical graphs not reported isomorphic"

-- Test 2: Isomorphic graphs (renamed vertices) produce same fingerprint
testIsomorphic :: IO ()
testIsomorphic = do
    let n = 5
        edges = [(0,1),(0,2),(1,3),(2,4)]
        perm = [2,0,4,1,3]  -- a bijection on {0..4}
        edgesPerm = permuteEdges perm edges
        fpOrig = graphFromEdges n edges
        fpPerm = graphFromEdges n edgesPerm
    assert (fingerprintValue fpOrig == fingerprintValue fpPerm) "Isomorphic graphs differ"
    assert (areIsomorphic fpOrig fpPerm) "Isomorphic graphs not reported isomorphic"

-- Test 3: Non‑isomorphic graphs should (with overwhelming probability) differ.
--   We use a deterministic construction where the hash is provably different.
testNonIsomorphic :: IO ()
testNonIsomorphic = do
    let n = 4
        edgesA = [(0,1),(2,3)]          -- two disjoint edges
        edgesB = [(0,1),(1,2),(2,3)]    -- a path of length 3
        fpA = graphFromEdges n edgesA
        fpB = graphFromEdges n edgesB
    assert (fingerprintValue fpA /= fingerprintValue fpB) "Non‑isomorphic graphs collided"
    assert (not (areIsomorphic fpA fpB)) "Non‑isomorphic graphs reported isomorphic"

-- Test 4: Streaming interface yields same result as batch construction
testStreaming :: IO ()
testStreaming = do
    let n = 7
        edges = [(0,3),(1,4),(2,5),(3,6),(0,6)]
        fpBatch = graphFromEdges n edges
        fpStream = streamEdges (initFingerprint n) edges
    assert (fingerprintValue fpBatch == fingerprintValue fpStream) "Streaming hash mismatch"
    assert (areIsomorphic fpBatch fpStream) "Streaming fingerprint not isomorphic to batch"

-- Run all tests
main :: IO ()
main = do
    testIdentical
    testIsomorphic
    testNonIsomorphic
    testStreaming
    putStrLn "All tests passed."
