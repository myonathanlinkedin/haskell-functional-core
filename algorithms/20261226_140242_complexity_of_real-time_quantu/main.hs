module Main where

import Core
import Data.Complex (Complex(..))
import System.Exit (exitFailure)

-- Simple assertion helper
assert :: Bool -> String -> IO ()
assert True _ = return ()
assert False msg = putStrLn ("Assertion failed: " ++ msg) >> exitFailure

-- Tolerance for floating‑point comparisons
eps :: Double
eps = 1e-9

-- Pauli‑X Hamiltonian (2×2)
pauliX :: Matrix
pauliX = [ [0 :+ 0, 1 :+ 0]
        , [1 :+ 0, 0 :+ 0] ]

-- Initial state |0⟩
state0 :: Vector
state0 = [1 :+ 0, 0 :+ 0]

-- Expected state after evolution with t = pi (U = -I)
expectedStatePi :: Vector
expectedStatePi = map ((-1) *) state0

-- Test that the matrix exponential of zero matrix is identity
testExpZero :: IO ()
testExpZero = do
    let zero = replicate 3 (replicate 3 (0 :+ 0))
        u = matExpTaylor zero 1e-12
        i = identity 3
    assert (approxEqualMatrix eps u i) "exp(0) should be identity"

-- Test unitarity of the evolution operator for Pauli‑X at t = 0.5
testUnitarity :: IO ()
testUnitarity = do
    let t = 0.5
        u = timeEvolution pauliX t
        uDag = map (map conjugate) (transpose u)  -- U†
        prod = matMul u uDag
        i = identity 2
    assert (approxEqualMatrix eps prod i) "U(t) should be unitary"

-- Test norm preservation of a state under evolution
testNormPreservation :: IO ()
testNormPreservation = do
    let t = 1.234
        u = timeEvolution pauliX t
        v = applyEvolution u state0
    assert (abs (norm2 v - 1) < eps) "State norm must stay 1"

-- Test known analytic result for t = pi (U = -I)
testPiEvolution :: IO ()
testPiEvolution = do
    let t = pi
        u = timeEvolution pauliX t
        v = applyEvolution u state0
    assert (approxEqualVector eps v expectedStatePi) "U(pi) should flip sign of |0⟩"

-- Run all tests
main :: IO ()
main = do
    putStrLn "Running Core module tests..."
    testExpZero
    testUnitarity
    testNormPreservation
    testPiEvolution
    putStrLn "All tests passed."
