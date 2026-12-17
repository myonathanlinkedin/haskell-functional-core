module Main where

import Core
import qualified Data.IntMap.Strict as IM
import System.Exit (exitFailure)

-- Simple test harness ---------------------------------------------------------

runTest :: String -> Bool -> IO ()
runTest name result = putStrLn $ name ++ ": " ++ (if result then "PASS" else "FAIL")

assert :: Bool -> IO ()
assert True = return ()
assert False = exitFailure

-- Test graphs ---------------------------------------------------------------

triangle :: Graph
triangle = mkGraph [(1,2),(2,3),(3,1)]

square :: Graph
square = mkGraph [(1,2),(2,3),(3,4),(4,1)]

k2_3 :: Graph
k2_3 = mkGraph [(1,4),(1,5),(1,6),(2,4),(2,5),(2,6)]

k5 :: Graph
k5 = mkGraph [(i,j) | i <- [1..5], j <- [i+1..5]]

-- Expected outcomes ---------------------------------------------------------

planarTests :: [(String, Graph)]
planarTests =
    [ ("Triangle", triangle)
    , ("Square", square)
    , ("K2,3", k2_3)
    ]

nonPlanarTests :: [(String, Graph)]
nonPlanarTests = [ ("K5", k5) ]

-- Execute a single test -----------------------------------------------------

testLayout :: String -> Graph -> Int -> Bool -> IO ()
testLayout name g k shouldSucceed = do
    let result = trackLayout k g
    let ok = case result of
                Just assign -> verifyLayout g assign
                Nothing     -> False
    runTest name (ok == shouldSucceed)

-- Main -----------------------------------------------------------------------

main :: IO ()
main = do
    putStrLn "=== Track Layout Tests (k = 4) ==="
    mapM_ (\(n,g) -> testLayout n g 4 True) planarTests
    mapM_ (\(n,g) -> testLayout n g 4 False) nonPlanarTests

    -- Additional sanity checks
    let Just assignTri = trackLayout 4 triangle
    assert (verifyLayout triangle assignTri)

    let Just assignSq = trackLayout 4 square
    assert (verifyLayout square assignSq)

    putStrLn "All tests completed."
