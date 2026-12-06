module Main where

import Types
import Engine
import Control.Exception (assert)
import System.Exit (exitFailure, exitSuccess)

epsilon :: Double
epsilon = 1e-6

approxEqual :: Double -> Double -> Bool
approxEqual a b = abs (a - b) < epsilon

assertApproxEqual :: String -> Double -> Double -> IO ()
assertApproxEqual msg a b =
  if approxEqual a b
    then return ()
    else do
      putStrLn $ "Assertion failed: " ++ msg ++
                 " (expected " ++ show b ++ ", got " ++ show a ++ ")"
      exitFailure

assertSignalApprox :: String -> Signal -> Signal -> IO ()
assertSignalApprox msg xs ys = mapM_ (\(i,(x,y)) -> assertApproxEqual (msg ++ " at index " ++ show i) x y) (zip [0..] (zip xs ys))

main :: IO ()
main = do
  -- Define a simple line graph with 3 nodes: 0--1--2
  let lineGraph = Graph 3 [(0,1),(1,2)]

  -- Test 1: diffusionFilter with k = 0 should return the original signal
  let sig1 = [1.0, 2.0, 3.0]
  let out1 = diffusionFilter 0 lineGraph sig1
  assert (out1 == sig1) (putStrLn "Test 1 passed.")

  -- Test 2: after many diffusion steps the signal should converge to the average value
  let sig2 = [1.0, 2.0, 3.0]
  let avg  = sum sig2 / fromIntegral (length sig2)   -- 2.0
  let out2 = diffusionFilter 20 lineGraph sig2
  assertSignalApprox "Diffusion convergence" out2 (replicate 3 avg)

  putStrLn "All tests passed."
  exitSuccess
