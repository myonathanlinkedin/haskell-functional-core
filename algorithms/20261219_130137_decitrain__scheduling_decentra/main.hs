module Main where

import Core
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True _ = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Test data generators
task :: TaskId -> Int -> Task
task tid req = Task { taskId = tid, computeReq = req }

worker :: WorkerId -> Int -> Worker
worker wid cap = Worker { workerId = wid, capacity = cap, currentLoad = 0 }

-- Unit tests
testEmpty :: IO ()
testEmpty = do
    let res = scheduleTasks [] [worker 1 10]
    assert (res == Right []) "Empty task list should yield empty schedule."

testSingleAssignment :: IO ()
testSingleAssignment = do
    let t = task 1 5
        w = worker 1 10
        expected = Right [(t, 1)]
    assert (scheduleTasks [t] [w] == expected) "Single task should be assigned to the only worker."

testLoadBalancing :: IO ()
testLoadBalancing = do
    let tasks = [task 1 3, task 2 4, task 3 2]
        workers = [worker 1 10, worker 2 10]
        Right sched = scheduleTasks tasks workers
        loads = foldr (\(_, wid) acc -> (wid, 1) : acc) [] sched
        -- Count assignments per worker
        count wId = length $ filter ((== wId) . fst) loads
    assert (count 1 == 2 && count 2 == 1) "Load should be balanced: worker 1 gets two tasks, worker 2 gets one."

testCapacityOverflow :: IO ()
testCapacityOverflow = do
    let t = task 1 15
        w = worker 1 10
        res = scheduleTasks [t] [w]
    case res of
        Left _ -> return ()
        Right _ -> assert False "Task exceeding capacity should fail."

testMultipleWorkers :: IO ()
testMultipleWorkers = do
    let tasks = [task 1 4, task 2 4, task 3 4]
        workers = [worker 1 5, worker 2 5, worker 3 5]
        res = scheduleTasks tasks workers
    case res of
        Left _ -> return ()
        Right _ -> assert False "Not all tasks fit; should return error."

runAllTests :: IO ()
runAllTests = do
    testEmpty
    testSingleAssignment
    testLoadBalancing
    testCapacityOverflow
    testMultipleWorkers
    putStrLn "All tests passed."

main :: IO ()
main = runAllTests
