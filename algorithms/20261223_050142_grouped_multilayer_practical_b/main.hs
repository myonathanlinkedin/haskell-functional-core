module Main where

import Types
import Engine
import System.Exit (exitFailure)

--------------------------------------------------------------------
-- Simple assertion helper (pure, throws runtime error on failure)
--------------------------------------------------------------------
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("ASSERTION FAILED: " ++ msg) >> exitFailure

--------------------------------------------------------------------
-- Unit test: a single request should be decided by all honest nodes
--------------------------------------------------------------------
testSimpleConsensus :: IO ()
testSimpleConsensus = do
  let nodes = [0,1,2,3]                     -- 3f+1 nodes, f = 1
      clientReq = Request 42 "increment"
      finalStates = simulateRequest nodes clientReq

      -- Extract decided requests from each node
      decisions = map (\(_,st) -> decidedRequests st) finalStates

  -- All nodes must have exactly one decision, identical to the original request
  assert (all ((== [(1, clientReq)]) .) decisions)
         "All nodes should decide exactly the original request"

  -- Additionally, ensure that the log contains the required number of prepares/commits
  let logChecks = all (\(_,st) ->
                         case lookupLog 1 st of
                           Just (_,_,_,ps,cs) ->
                             length ps >= 2 * f + 1 && length cs >= 2 * f + 1
                           Nothing -> False) finalStates
  assert logChecks "Log must contain ≥2f+1 prepares and commits"

--------------------------------------------------------------------
-- Demonstration driver
--------------------------------------------------------------------
main :: IO ()
main = do
  putStrLn "Running Grouped Multilayer PBFT unit tests..."
  testSimpleConsensus
  putStrLn "All tests passed. Demo execution complete."

// End of files.
