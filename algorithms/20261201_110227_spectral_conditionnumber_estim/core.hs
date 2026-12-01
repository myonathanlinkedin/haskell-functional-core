module Core (
    SparseMatrix,
    conditionNumber
) where

import Prelude

-- Sparse matrix represented as list of rows,
-- each row is a list of (column index, value) pairs.
type SparseMatrix = [[(Int, Double)]]

-- Convert a sparse matrix to a dense representation.
toDense :: SparseMatrix -> [[Double]]
toDense rows = map rowToDense rows
  where
    ncols = maximum $ 0 : [c | row <- rows, (c, _) <- row]
    rowToDense row = [lookupVal i row | i <- [0..ncols]]
    lookupVal i = maybe 0 id . lookup i

-- Transpose a sparse matrix.
transposeSparse :: SparseMatrix -> SparseMatrix
transposeSparse rows = map colToSparse [0..maxCol]
  where
    maxCol = maximum $ 0 : [c | row <- rows, (c, _) <- row]
    colToSparse c = [(r, v) | (r, row) <- zip [0..] rows,
                              (colIdx, v) <- row, colIdx == c]

-- Dense matrix-vector multiplication.
matVec :: [[Double]] -> [Double] -> [Double]
matVec m v = map (dot v) m
  where
    dot xs ys = sum $ zipWith (*) xs ys

-- Dense matrix-matrix multiplication.
matMul :: [[Double]] -> [[Double]] -> [[Double]]
matMul a b = [[ dot row col | col <- transpose b ] | row <- a]
  where
    transpose ([]:_) = []
    transpose x = map head x : transpose (map tail x)
    dot xs ys = sum $ zipWith (*) xs ys

-- Euclidean norm of a vector.
norm2 :: [Double] -> Double
norm2 v = sqrt $ sum $ map (^2) v

-- Power iteration to estimate the largest eigenvalue of a symmetric matrix.
powerIteration :: [[Double]] -> Int -> Double
powerIteration a iters = sqrt $ iteratePower initVec iters
  where
    n = length a
    initVec = replicate n (1.0 / fromIntegral n)
    iteratePower v 0 = rayleigh a v
    iteratePower v k = iteratePower v' (k-1)
      where
        w = matVec a v
        lambda = rayleigh a v
        v' = map (/ norm2 w) w
    rayleigh m x = let mx = matVec m x in dot x mx / dot x x
    dot xs ys = sum $ zipWith (*) xs ys

-- Solve a linear system Ax = b using Gaussian elimination with partial pivoting.
solveLinear :: [[Double]] -> [Double] -> [Double]
solveLinear a b = backSubstitute u y
  where
    n = length a
    -- Augment matrix with RHS.
    aug = zipWith (++) a (map (:[]) b)

    -- Forward elimination with partial pivoting.
    u = forwardElim aug 0

    forwardElim m k
      | k >= n = map (take n) m
      | otherwise = forwardElim m' (k+1)
      where
        -- Find pivot row.
        pivotRow = maximumBy (\i j -> compare (abs ((m !! i) !! k)) (abs ((m !! j) !! k))) [k..n-1]
        maximumBy _ [] = error "Empty list in maximumBy"
        maximumBy f (x:xs) = foldl (\acc y -> if f y acc == GT then y else acc) x xs
        -- Swap pivot row with current row.
        mSwapped = if pivotRow /= k then swapRows k pivotRow m else m
        swapRows i j xs = let ri = xs !! i
                              rj = xs !! j
                          in [ if idx == i then rj else if idx == j then ri else row
                             | (row, idx) <- zip xs [0..] ]
        -- Eliminate below.
        pivotElem = (mSwapped !! k) !! k
        m' = [ if i <= k then row else eliminateRow k pivotElem (mSwapped !! k) row i
             | (row, i) <- zip mSwapped [0..] ]

        eliminateRow pivRow pivElem pivRowVec targetRow i =
          let factor = (targetRow !! pivRow) / pivElem
              newRow = zipWith (\t p -> t - factor * p) targetRow pivRowVec
          in newRow

    -- Back substitution.
    backSubstitute uMat yVec = reverse $ foldl solveRow [] (zip (reverse uMat) [0..])
      where
        y = map last uMat
        solveRow acc (row, idx) =
          let known = zip (drop (n - idx) (reverse acc)) (drop (n - idx) (reverse row))
              sumKnown = sum [ coeff * val | (coeff, val) <- known ]
              xi = (y !! (n - idx - 1) - sumKnown) / (row !! (n - idx - 1))
          in xi : acc

-- Inverse power iteration to estimate the smallest eigenvalue of a symmetric positive definite matrix.
inversePowerIteration :: [[Double]] -> Int -> Double
inversePowerIteration a iters = sqrt $ iterateInvPower initVec iters
  where
    n = length a
    initVec = replicate n (1.0 / fromIntegral n)
    iterateInvPower v 0 = rayleigh a v
    iterateInvPower v k = iterateInvPower v' (k-1)
      where
        w = solveLinear a v
        lambda = rayleigh a w
        v' = map (/ norm2 w) w
    rayleigh m x = let mx = matVec m x in dot x mx / dot x x
    dot xs ys = sum $ zipWith (*) xs ys

-- Estimate the spectral condition number of a sparse matrix using the 2-norm.
conditionNumber :: SparseMatrix -> Int -> Double
conditionNumber spMat iters
  | sigmaMin <= 0 = 1/0  -- Infinity for singular matrices.
  | otherwise = sigmaMax / sigmaMin
  where
    denseA = toDense spMat
    aT = transpose denseA
    ata = matMul aT denseA               -- A^T * A is symmetric positive semi-definite.
    sigmaMax = powerIteration ata iters
    sigmaMin = inversePowerIteration ata iters
