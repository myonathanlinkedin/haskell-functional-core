module Main where

import Bloom
import Data.Word (Word64)
import System.Exit (exitFailure)

-- Simple assertion helper.
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("ASSERTION FAILED: " ++ msg) >> exitFailure

-- Test 1: basic insertion and membership.
testBasic :: IO ()
testBasic = do
    let bf0 = empty 1024 4
        bf1 = add bf0 42
        bf2 = add bf1 100
    assert (member bf2 42)   "42 should be present"
    assert (member bf2 100)  "100 should be present"
    assert (not (member bf2 7)) "7 should not be present (possible false positive ignored in test)"

-- Test 2: theoretical false‑positive probability matches known formula.
testTheoretical :: IO ()
testTheoretical = do
    let m = 2048
        k = 5
        n = 300
        bf = foldl add (empty m k) [0..(n-1)]
        fpr = theoreticalFPR bf
        -- Expected value computed independently:
        expected = (1 - exp (-(fromIntegral k) * fromIntegral n / fromIntegral m)) ** fromIntegral k
    assert (abs (fpr - expected) < 1e-12) "Theoretical FPR mismatch"

-- Test 3: empirical false‑positive rate approximates theory.
testEmpirical :: IO ()
testEmpirical = do
    let m = 4096
        k = 7
        n = 500
        bf = foldl add (empty m k) [0..(n-1)]
        theory = theoreticalFPR bf
        sample = 20000
        seed   = 12345
        empirical = empiricalFPR bf sample seed
        diff = abs (empirical - theory)
    assert (diff < 0.02) ("Empirical FPR deviates too much: " ++ show diff)

-- Test 4: countElements reflects number of insertions.
testCount :: IO ()
testCount = do
    let bf = foldl add (empty 256 3) [10,20,30,40]
    assert (countElements bf == 4) "Element count should be 4"

-- Run all tests.
main :: IO ()
main = do
    putStrLn "Running Bloom filter tests..."
    testBasic
    testTheoretical
    testEmpirical
    testCount
    putStrLn "All tests passed."
