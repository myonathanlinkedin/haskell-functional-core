module Main where

import Types
import Engine
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)

-- | Simple assertion helper.
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- | Unit tests covering insertion, retrieval, compression, and eviction.
runTests :: IO ()
runTests = do
  let emptyCache = Map.empty :: KVCache

  -- Insert three entries.
  let cache1 = insertKV 1 [1.0, 2.0, 3.0] emptyCache
  let cache2 = insertKV 2 [0.1, 0.2]      cache1
  let cache3 = insertKV 3 [5.0, 5.0, 5.0] cache2

  -- Verify sizes.
  assert (Map.size cache3 == 3) "Cache should contain 3 entries after insertion."

  -- Retrieve token 2 and check access count increment.
  let (mvec, cache4) = retrieveKV 2 cache3
  assert (mvec == Just [0.1,0.2]) "Retrieve token 2 should return its vector."
  let Just entry2 = Map.lookup 2 cache4
  assert (keAccessCount entry2 == 1) "Access count for token 2 should be 1."

  -- Retrieve token 2 again.
  let (_, cache5) = retrieveKV 2 cache4
  let Just entry2' = Map.lookup 2 cache5
  assert (keAccessCount entry2' == 2) "Access count for token 2 should be 2."

  -- Compress with a high threshold to force compression of low-quality entry.
  let threshold = 0.5
  let cache6 = compressKV threshold cache5

  -- Token 2 has low values, quality should be low (< threshold) and thus compressed.
  let Just entry2c = Map.lookup 2 cache6
  assert (length (keValue entry2c) == 1) "Compressed vector for token 2 should have length 1."
  assert (keQuality entry2c <= threshold) "Quality after compression should not exceed threshold."

  -- Token 1 and 3 should remain unchanged (quality above threshold).
  let Just entry1c = Map.lookup 1 cache6
  let Just entry3c = Map.lookup 3 cache6
  assert (keValue entry1c == [1.0,2.0,3.0]) "Token 1 should be unchanged after compression."
  assert (keValue entry3c == [5.0,5.0,5.0]) "Token 3 should be unchanged after compression."

  -- Evict to capacity 2 (currently 3 entries).
  let cache7 = evictIfNeeded 2 cache6
  assert (Map.size cache7 == 2) "Cache should have size 2 after eviction."

  -- The evicted entry should be the one with lowest (quality * accessCount).
  -- Token 2 has quality low and accessCount 2, token 1 has higher quality and 0 accesses.
  let remainingTokens = Map.keys cache7
  assert (2 `elem` remainingTokens) "Token 2 should survive due to higher access count."
  assert (1 `elem` remainingTokens || 3 `elem` remainingTokens) "Either token 1 or 3 should remain."

  putStrLn "All tests passed."

main :: IO ()
main = do
  putStrLn "Running Contention-Aware KV Cache unit tests..."
  runTests
  putStrLn "Demo complete."
