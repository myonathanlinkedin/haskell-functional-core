module Core (
    Complex,
    Matrix,
    Vector,
    identity,
    matAdd,
    matScale,
    matMul,
    matExpTaylor,
    timeEvolution,
    applyEvolution,
    norm2,
    approxEqualMatrix,
    approxEqualVector
) where

import Data.Complex (Complex(..), magnitude)
import Data.List (transpose)

type Complex = Complex Double
type Matrix = [[Complex]]
type Vector = [Complex]

-- | Create an n x n identity matrix
identity :: Int -> Matrix
identity n = [ [ if i == j then 1 :+ 0 else 0 :+ 0 | j <- [1..n] ] | i <- [1..n] ]

-- | Element‑wise addition of matrices (same dimensions required)
matAdd :: Matrix -> Matrix -> Matrix
matAdd a b = zipWith (zipWith (+)) a b

-- | Scale a matrix by a scalar
matScale :: Complex -> Matrix -> Matrix
matScale s = map (map (s*))

-- | Matrix multiplication (a: m×k, b: k×n) -> m×n
matMul :: Matrix -> Matrix -> Matrix
matMul a b = let bt = transpose b
             in [ [ sum $ zipWith (*) rowA colB | colB <- bt ] | rowA <- a ]

-- | Compute the matrix exponential using a Taylor series.
--   The series stops when the Frobenius norm of the next term falls below eps.
matExpTaylor :: Matrix -> Double -> Matrix
matExpTaylor a eps = go (identity n) (identity n) 1
  where
    n = length a
    go :: Matrix -> Matrix -> Int -> Matrix
    go acc term k =
        let term' = matScale (1 / fromIntegral k :+ 0) (matMul term a)
            acc'  = matAdd acc term'
        in if frobeniusNorm term' < eps then acc' else go acc' term' (k+1)

-- | Frobenius norm of a matrix
frobeniusNorm :: Matrix -> Double
frobeniusNorm m = sqrt . sum $ map (\c -> magnitude c ** 2) (concat m)

-- | Compute the unitary time‑evolution operator U(t) = exp(-i H t)
timeEvolution :: Matrix -> Double -> Matrix
timeEvolution h t = matExpTaylor (matScale ((-0) :+ (-t)) h) 1e-12

-- | Apply a unitary matrix to a state vector
applyEvolution :: Matrix -> Vector -> Vector
applyEvolution u v = [ sum $ zipWith (*) row v | row <- u ]

-- | Euclidean norm (L2) of a vector
norm2 :: Vector -> Double
norm2 v = sqrt . sum $ map (\c -> magnitude c ** 2) v

-- | Approximate equality for matrices (element‑wise tolerance)
approxEqualMatrix :: Double -> Matrix -> Matrix -> Bool
approxEqualMatrix eps a b = and $ zipWith approxRow a b
  where
    approxRow r1 r2 = and $ zipWith (\x y -> magnitude (x - y) < eps) r1 r2

-- | Approximate equality for vectors
approxEqualVector :: Double -> Vector -> Vector -> Bool
approxEqualVector eps v1 v2 = and $ zipWith (\x y -> magnitude (x - y) < eps) v1 v2
