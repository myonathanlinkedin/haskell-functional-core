module Main where

import Core
import System.Exit (exitFailure, exitSuccess)

-- Simple assertion helper; aborts on failure.
assert :: Bool -> String -> IO ()
assert True _   = return ()
assert False m  = putStrLn ("Assertion failed: " ++ m) >> exitFailure

runTests :: IO ()
runTests = do
    -- Start with an empty store.
    let se0 = empty :: StratumEngine String Int
    assert (highest se0 == Nothing) "highest on empty store"

    -- Insert three entries with distinct priorities.
    let se1 = insert "a" 10 5 $ insert "b" 20 3 $ insert "c" 30 7 se0
    assert (get "b" se1 == Just 20) "lookup value for key b"
    assert (getPriority "c" se1 == Just 7) "lookup priority for key c"

    -- Promote key "a" by 3 (5 -> 2).
    let se2 = promote "a" 3 se1
    assert (getPriority "a" se2 == Just 2) "promotion of key a"

    -- Demote key "b" by 5 (3 -> 8).
    let se3 = demote "b" 5 se2
    assert (getPriority "b" se3 == Just 8) "demotion of key b"

    -- The highest‑priority entry should now be "a".
    case highest se3 of
        Just ("a",10,2) -> return ()
        _               -> assert False "highest entry after promote/demote"

    -- Delete key "a" and verify removal.
    let se4 = delete "a" se3
    assert (get "a" se4 == Nothing) "deletion of key a"
    assert (length (toList se4) == 2) "store size after deletion"

    putStrLn "All tests passed."
    exitSuccess

main :: IO ()
main = runTests
