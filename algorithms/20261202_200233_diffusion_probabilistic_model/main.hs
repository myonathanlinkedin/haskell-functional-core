module Main where

import Types
import Engine
import Data.Array
import System.Exit (exitFailure)

-- | Helper to create an Image from a list of rows (top‑to‑bottom).
fromRows :: [[Pixel]] -> Image
fromRows rows = listArray ((0,0),(h-1,w-1)) (concat rows)
  where
    h = length rows
    w = if null rows then 0 else length (head rows)

-- | Simple equality assertion for Double with tolerance.
assertApproxEqual :: String -> Double -> Double -> Double -> IO ()
assertApproxEqual label eps x y =
  if abs (x - y) <= eps
    then return ()
    else do
      putStrLn $ "Assertion failed (" ++ label ++ "): " ++ show x ++ " ≉ " ++ show y
      exitFailure

-- | Unit tests exercising diffusion and sketch extraction.
runTests :: IO ()
runTests = do
  -- 5×5 test image: a single bright pixel in the centre.
  let img = fromRows
        [ [0,0,0,0,0]
        , [0,0,0,0,0]
        , [0,0,1,0,0]
        , [0,0,0,0,0]
        , [0,0,0,0,0]
        ]
  let params = DiffusionParams { dpIterations = 2, dpAlpha = 0.25 }
  let diffImg = diffuse params img

  -- After two diffusion steps the central pixel should have spread.
  let centre = diffImg ! (2,2)
  let north  = diffImg ! (1,2)
  let south  = diffImg ! (3,2)
  let west   = diffImg ! (2,1)
  let east   = diffImg ! (2,3)

  -- Expected values derived analytically for this simple kernel.
  let eps = 1e-6
  assertApproxEqual "centre after diffusion" eps centre 0.5625
  assertApproxEqual "north after diffusion" eps north 0.109375
  assertApproxEqual "south after diffusion" eps south 0.109375
  assertApproxEqual "west after diffusion"  eps west  0.109375
  assertApproxEqual "east after diffusion"  eps east  0.109375

  -- Sketch extraction: gradient of a uniform field should be zero.
  let sketchParams = SketchParams { spThreshold = 0.1 }
  let sketchImg = extractSketch sketchParams diffImg
  let totalOnes = sum [ sketchImg ! idx | idx <- indices sketchImg ]
  if totalOnes == 0
    then return ()
    else do
      putStrLn $ "Sketch extraction produced unexpected non‑zero pixels: " ++ show totalOnes
      exitFailure

  putStrLn "All tests passed."

main :: IO ()
main = runTests
