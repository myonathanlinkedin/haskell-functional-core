module Main where

import Core
import Data.Complex (magnitude)
import System.Exit (exitFailure, exitSuccess)

-- | Helper to compare two complex numbers within a relative tolerance.
approxEqual :: Complex Double -> Complex Double -> Double -> Bool
approxEqual a b eps
    | magnitude b == 0 = magnitude a < eps
    | otherwise        = magnitude (a - b) / magnitude b < eps

-- | Simple assertion that aborts the program on failure.
assert :: Bool -> String -> IO ()
assert True  _   = return ()
assert False msg = putStrLn ("ASSERTION FAILED: " ++ msg) >> exitFailure

-- | Construct a set of on‑shell massless momenta for testing.
--   The momenta are chosen such that all Mandelstam invariants are positive.
testMomenta4 :: [Momentum]
testMomenta4 =
    [ (5.0,  4.0,  0.0,  3.0)   -- p1
    , (5.0, -4.0,  0.0, -3.0)   -- p2
    , (5.0,  0.0,  4.0, -3.0)   -- p3
    , (5.0,  0.0, -4.0,  3.0)   -- p4
    ]

-- | Expected Parke‑Taylor amplitude for the 4‑point MHV configuration
--   (negative helicities on legs 1 and 2).  Using the surrogate ⟨ij⟩ = √s_{ij},
--   the analytic value is:
--       A = ⟨12⟩⁴ / (⟨12⟩⟨23⟩⟨34⟩⟨41⟩)
--         = ⟨12⟩³ / (⟨23⟩⟨34⟩⟨41⟩)
expected4pt :: Complex Double
expected4pt = let p = testMomenta4
                  a12 = angle (p!!0) (p!!1)
                  a23 = angle (p!!1) (p!!2)
                  a34 = angle (p!!2) (p!!3)
                  a41 = angle (p!!3) (p!!0)
               in (a12 ^ 4) / (a12 * a23 * a34 * a41)

-- | Run all unit tests.
runTests :: IO ()
runTests = do
    -- Test 1: single‑minus amplitude must be zero.
    let config1 = zip testMomenta4 [Neg, Pos, Pos, Pos]
    let amp1 = amplitudeGluon config1
    assert (amp1 == 0 :+ 0) "Single‑minus amplitude should be zero."

    -- Test 2: all‑plus amplitude must be zero.
    let config2 = zip testMomenta4 (replicate 4 Pos)
    let amp2 = amplitudeGluon config2
    assert (amp2 == 0 :+ 0) "All‑plus amplitude should be zero."

    -- Test 3: correct MHV (two negatives) amplitude for 4‑point case.
    let config3 = zip testMomenta4 [Neg, Neg, Pos, Pos]
    let amp3 = amplitudeGluon config3
    let ok3 = approxEqual amp3 expected4pt 1e-12
    assert ok3 ("4‑point MHV amplitude mismatch. Got " ++ show amp3 ++
                ", expected " ++ show expected4pt)

    putStrLn "All tests passed."

main :: IO ()
main = runTests >> exitSuccess
