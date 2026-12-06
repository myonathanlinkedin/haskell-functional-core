module Engine where

import Types
import Data.List (transpose)
import qualified Data.List as List

-- | Build the adjacency matrix A of a graph.
adjacencyMatrix :: Graph -> [[Double]]
adjacencyMatrix g = [[ if (i,j) `elem` es || (j,i) `elem` es then 1.0 else 0.0
                     | j <- [0 .. n-1] ] | i <- [0 .. n-1] ]
  where
    n  = numNodes g
    es = edges g

-- | Build the degree matrix D (as a list of diagonal entries).
degreeVector :: Graph -> [Double]
degreeVector g = map fromIntegral degrees
  where
    n = numNodes g
    es = edges g
    degs = [ length [ () | (u,v) <- es, u == i || v == i ] | i <- [0 .. n-1] ]
    degrees = degs

-- | Compute D^{-1/2} as a diagonal matrix represented by a vector.
invSqrtDegreeVector :: Graph -> [Double]
invSqrtDegreeVector g = map (\d -> if d == 0 then 0 else 1 / sqrt d) (degreeVector g)

-- | Normalized Laplacian L = I - D^{-1/2} * A * D^{-1/2}
normalizedLaplacian :: Graph -> [[Double]]
normalizedLaplacian g = zipWith (zipWith (-)) iMatrix dAdj
  where
    n = numNodes g
    a = adjacencyMatrix g
    dInvSqrt = invSqrtDegreeVector g
    -- D^{-1/2} * A * D^{-1/2}
    dAdj = [ [ dInvSqrt !! i * a !! i !! j * dInvSqrt !! j | j <- [0..n-1] ] | i <- [0..n-1] ]
    iMatrix = identityMatrix n

-- | Identity matrix of size n.
identityMatrix :: Int -> [[Double]]
identityMatrix n = [ [ if i == j then 1.0 else 0.0 | j <- [0..n-1] ] | i <- [0..n-1] ]

-- | Matrix–vector multiplication.
matVecMul :: [[Double]] -> [Double] -> [Double]
matVecMul m v = map (dot v) m
  where
    dot xs ys = sum $ zipWith (*) xs ys

-- | Matrix–matrix multiplication.
matMul :: [[Double]] -> [[Double]] -> [[Double]]
matMul a b = [ [ dot row col | col <- transpose b ] | row <- a ]
  where
    dot xs ys = sum $ zipWith (*) xs ys

-- | Compute the diffusion step matrix M = I - L.
diffusionStepMatrix :: Graph -> [[Double]]
diffusionStepMatrix g = zipWith (zipWith (-)) iMatrix l
  where
    n = numNodes g
    iMatrix = identityMatrix n
    l = normalizedLaplacian g

-- | Apply k diffusion steps to a signal.
diffusionFilter :: Int -> Graph -> Signal -> Signal
diffusionFilter k g signal
  | k <= 0    = signal
  | otherwise = iterateStep k (diffusionStepMatrix g) signal
  where
    iterateStep 0 _ s = s
    iterateStep cnt m s = iterateStep (cnt - 1) m (matVecMul m s)
-}
