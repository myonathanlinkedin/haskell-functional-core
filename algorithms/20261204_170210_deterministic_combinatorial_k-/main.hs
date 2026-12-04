module Main where

import Types (EditOp(..), Distance)
import Engine (kDyckEditDistance)
import System.Exit (exitFailure)

-- | Simple assertion helper.
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- | Test suite exercising edge cases and typical scenarios.
runTests :: IO ()
runTests = do
    -- Identical strings: distance 0.
    assert (kDyckEditDistance 0 "abc" "abc" == Just 0) "identical strings with k=0"

    -- Single insertion.
    assert (kDyckEditDistance 1 "abc" "abxc" == Just 1) "single insertion within bound"

    -- Single deletion.
    assert (kDyckEditDistance 1 "abxc" "abc" == Just 1) "single deletion within bound"

    -- Single substitution.
    assert (kDyckEditDistance 1 "abc" "axc" == Just 1) "single substitution within bound"

    -- Distance exceeds bound.
    assert (kDyckEditDistance 1 "abc" "axyd" == Nothing) "exceeds bound returns Nothing"

    -- Empty source.
    assert (kDyckEditDistance 3 "" "xyz" == Just 3) "empty source with insertions"

    -- Empty target.
    assert (kDyckEditDistance 2 "ab" "" == Just 2) "empty target with deletions"

    -- Zero bound with differing strings.
    assert (kDyckEditDistance 0 "a" "b" == Nothing) "zero bound with mismatch"

    -- Larger bound, moderate distance.
    assert (kDyckEditDistance 5 "kitten" "sitting" == Just 3) "classic example"

    putStrLn "All tests passed."

-- | Demonstration driver.
demo :: IO ()
demo = do
    let s = "intention"
        t = "execution"
        k = 5
    case kDyckEditDistance k s t of
        Just d  -> putStrLn $ "Edit distance between \"" ++ s ++ "\" and \"" ++ t ++ "\" (k=" ++ show k ++ ") is " ++ show d
        Nothing -> putStrLn $ "Distance exceeds bound k=" ++ show k

main :: IO ()
main = do
    runTests
    demo
