module Main where

import Core
import System.Exit (exitFailure)

assert :: Bool -> String -> IO ()
assert True _ = return ()
assert False msg = putStrLn ("ASSERTION FAILED: " ++ msg) >> exitFailure

-- Helper to build histories more readably.
inv :: OpId -> Op -> Event
inv = Inv

resp :: OpId -> Result -> Event
resp = Resp

-- Test 1: Simple write followed by read (linearizable).
hist1 :: History
hist1 =
  [ inv 1 (Write 1)
  , resp 1 WriteResult
  , inv 2 Read
  , resp 2 (ReadResult 1)
  ]

-- Test 2: Read after write returns stale value (non‑linearizable).
hist2 :: History
hist2 =
  [ inv 1 (Write 1)
  , resp 1 WriteResult
  , inv 2 Read
  , resp 2 (ReadResult 0)
  ]

-- Test 3: Overlapping write and read; read returns old value (linearizable).
hist3 :: History
hist3 =
  [ inv 1 (Write 1)
  , inv 2 Read
  , resp 2 (ReadResult 0)
  , resp 1 WriteResult
  ]

runTest :: String -> History -> Bool -> IO ()
runTest name h expected = do
  case linearizable h of
    Left err -> putStrLn ("Error in " ++ name ++ ": " ++ err) >> exitFailure
    Right ok -> assert (ok == expected) (name ++ " expected " ++ show expected ++ " but got " ++ show ok)

main :: IO ()
main = do
  runTest "hist1 (linearizable)" hist1 True
  runTest "hist2 (non‑linearizable)" hist2 False
  runTest "hist3 (linearizable with overlap)" hist3 True
  putStrLn "All tests passed."
