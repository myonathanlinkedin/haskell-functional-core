module Main where

import Core (Bloom, empty, fromList, insert, member, union)
import System.Exit (exitFailure)

-- Simple assertion helper.
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Test suite for the Bloom filter implementation.
runTests :: IO ()
runTests = do
  -- Test 1: Empty filter never reports membership.
  let bf0 = empty 128 3
  assert (not (member bf0 42)) "Empty filter reported membership"

  -- Test 2: Inserting a single element makes it a member.
  let bf1 = insert bf0 42
  assert (member bf1 42) "Inserted element not reported as member"

  -- Test 3: Non‑inserted element should usually be absent.
  assert (not (member bf1 7)) "Non‑inserted element falsely reported as member (possible false positive, but unlikely with small set)"

  -- Test 4: fromList builds equivalent filter.
  let elems = [1..20]
  let bf2 = fromList 256 4 elems
  mapM_ (\e -> assert (member bf2 e) ("Element " ++ show e ++ " missing after fromList")) elems

  -- Test 5: Union combines memberships.
  let bfA = fromList 256 4 [1,2,3,4,5]
  let bfB = fromList 256 4 [4,5,6,7,8]
  let bfU = union bfA bfB
  mapM_ (\e -> assert (member bfU e) ("Union missing element " ++ show e)) [1,2,3,4,5,6,7,8]

  -- Test 6: Union does not introduce false positives beyond constituent filters.
  assert (not (member bfU 99)) "Union introduced unexpected element"

  -- Test 7: Verify that duplicate inserts do not affect membership.
  let bfDup = insert (insert bf0 99) 99
  assert (member bfDup 99) "Duplicate insert failed"
  assert (member bfDup 99) "Duplicate insert altered result"

  putStrLn "All tests passed."

main :: IO ()
main = runTests
