module Main where

import Core
import Data.Maybe (isJust, fromJust)

-- Simple test harness
data TestResult = Pass | Fail String deriving Show

assert :: String -> Bool -> TestResult
assert name True  = Pass
assert name False = Fail ("Test failed: " ++ name)

-- Test cases
testInsertSearch :: TestResult
testInsertSearch =
    let lsm0 = emptyLSM 3
        lsm1 = insertLSM 10 "a" lsm0
        lsm2 = insertLSM 5  "b" lsm1
        lsm3 = insertLSM 15 "c" lsm2
        lsm4 = insertLSM 20 "d" lsm3  -- triggers flush
        res1 = searchLSM 10 lsm4
        res2 = searchLSM 5  lsm4
        res3 = searchLSM 15 lsm4
        res4 = searchLSM 20 lsm4
    in assert "Insert/Search" (res1 == Just "a" && res2 == Just "b" && res3 == Just "c" && res4 == Just "d")

testFlush :: TestResult
testFlush =
    let lsm0 = emptyLSM 5
        lsm1 = foldl (\t (k,v) -> insertLSM k v t) lsm0 [(1,"one"),(2,"two"),(3,"three")]
        lsm2 = flushLSM lsm1
    in assert "Flush" (inMem lsm2 == [] && searchLSM 2 lsm2 == Just "two")

testDuplicate :: TestResult
testDuplicate =
    let lsm0 = emptyLSM 3
        lsm1 = insertLSM 7 "first" lsm0
        lsm2 = insertLSM 7 "second" lsm1
    in assert "Duplicate key" (searchLSM 7 lsm2 == Just "second")

runTests :: IO ()
runTests = do
    let tests = [ ("Insert/Search", testInsertSearch)
                , ("Flush", testFlush)
                , ("Duplicate", testDuplicate)
                ]
    mapM_ (\(name, res) -> putStrLn $ name ++ ": " ++ show res) tests

main :: IO ()
main = runTests
