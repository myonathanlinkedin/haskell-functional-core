module Main where

import Core
import Data.Word (Word8)
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Fixed test vectors (4‑byte blocks)
plaintexts :: [[Word8]]
plaintexts =
  [ [0x00,0x11,0x22,0x33]
  , [0x44,0x55,0x66,0x77]
  , [0x88,0x99,0xaa,0xbb]
  , [0xcc,0xdd,0xee,0xff]
  , [0x0f,0x1e,0x2d,0x3c]
  ]

key :: [Word8]
key = [0x0a,0x0b,0x0c,0x0d]

-- Test 1: functional equivalence of normal and constant‑time encryption
testEquivalence :: IO ()
testEquivalence = mapM_ check plaintexts
  where
    check pt = do
      let ct1 = encrypt pt key
          ct2 = encryptCT pt key
      assert (ct1 == ct2) ("Ciphertexts differ for plaintext " ++ show pt)

-- Test 2: key recovery from data‑dependent cache traces
testAttackSuccess :: IO ()
testAttackSuccess = do
  let traces = map (snd . encryptWithCache) plaintexts
      recovered = attackRecoverKey plaintexts traces
  assert (recovered == Just key) ("Failed to recover key, got " ++ show recovered)

-- Test 3: attack should fail on constant‑time implementation
testAttackFailure :: IO ()
testAttackFailure = do
  let ctTraces = map (snd . encryptCTWithCache) plaintexts
      recovered = attackRecoverKey plaintexts ctTraces
  assert (recovered == Nothing) ("Attack unexpectedly succeeded, got " ++ show recovered)

main :: IO ()
main = do
  putStrLn "Running tests for AES cache‑attack demonstration..."
  testEquivalence
  putStrLn "  [OK] Normal vs constant‑time encryption match."
  testAttackSuccess
  putStrLn "  [OK] Key recovered from data‑dependent cache traces."
  testAttackFailure
  putStrLn "  [OK] No key recovered from constant‑time traces."
  putStrLn "All tests passed."
