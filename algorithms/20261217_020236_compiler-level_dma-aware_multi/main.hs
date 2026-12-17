module Main where

import Core
import System.Exit (exitFailure, exitSuccess)
import Control.Monad (when)

-- Simple test harness
runTest :: String -> Bool -> IO ()
runTest name cond = do
    putStrLn $ "Test " ++ name ++ ": " ++ (if cond then "PASS" else "FAIL")
    when (not cond) exitFailure

-- Sample objects for testing
sampleObjects :: [Object]
sampleObjects =
    [ Object 1 10 100 1 5   -- Small, high frequency, cheap in SPM
    , Object 2 20 50  2 4   -- Medium
    , Object 3 30 30  3 3   -- Larger, balanced
    , Object 4 40 10  4 2   -- Large, low frequency, DMA cheap
    ]

-- Expected best allocation for capacity 50:
-- Should pick objects 1 and 2 (size 30) because they give lowest total cost.
expectedBest :: Allocation
expectedBest = Allocation
    { allocCost = 100*1 + 50*2 + 30*3 + 10*2   -- objects 1,2 in SPM; 3,4 via DMA
    , allocDmaCnt = 2
    , allocIds = [2,1]  -- order not important
    }

main :: IO ()
main = do
    -- Test 1: Pareto set non-empty
    let pareto = allocatePareto 50 sampleObjects
    runTest "Pareto non-empty" (not (null pareto))

    -- Test 2: Best allocation matches expectation (cost and DMA count)
    let best = bestAllocation 50 sampleObjects
    runTest "Best cost" (allocCost best == allocCost expectedBest)
    runTest "Best DMA count" (allocDmaCnt best == allocDmaCnt expectedBest)

    -- Test 3: Edge case – zero capacity (all objects must use DMA)
    let bestZero = bestAllocation 0 sampleObjects
    let totalCostZero = sum [objFreq o * objDmaCost o | o <- sampleObjects]
    runTest "Zero capacity cost" (allocCost bestZero == totalCostZero)
    runTest "Zero capacity DMA count" (allocDmaCnt bestZero == length sampleObjects)

    -- Test 4: Empty object list
    let bestEmpty = bestAllocation 100 []
    runTest "Empty list cost" (allocCost bestEmpty == 0)
    runTest "Empty list DMA count" (allocDmaCnt bestEmpty == 0)

    putStrLn "All tests passed."
    exitSuccess
