module Engine where

import Types
import Data.Array
import Data.List (foldl')
import Control.Monad (guard)

-- | Perform a full diffusion according to the supplied parameters.
diffuse :: DiffusionParams -> Image -> Image
diffuse params img = iterate (diffuseStep (dpAlpha params)) img !! dpIterations params

-- | Single diffusion step: each pixel becomes a convex combination of its
--   current value and the average of its 4‑connected neighbours.
diffuseStep :: Double -> Image -> Image
diffuseStep alpha img = array bounds [ (idx, newVal idx) | idx <- indices img ]
  where
    bounds = bounds img
    newVal idx = (1 - alpha) * img ! idx + alpha * neighborAvg idx
    neighborAvg (i,j) = let ns = neighbours (i,j)
                            vals = [ img ! n | n <- ns ]
                        in if null vals then img ! (i,j) else sum vals / fromIntegral (length vals)

-- | 4‑connected neighbour coordinates, clipped to the image bounds.
neighbours :: (Int,Int) -> [(Int,Int)]
neighbours (i,j) = do
  (di,dj) <- [(-1,0),(1,0),(0,-1),(0,1)]
  let ni = i + di
      nj = j + dj
  guard (ni >= 0 && nj >= 0)   -- upper bound will be enforced later by lookup
  return (ni,nj)

-- | Compute a simple gradient magnitude using the Sobel operator.
gradientMagnitude :: Image -> Image
gradientMagnitude img = array bnds [ (idx, mag idx) | idx <- indices img ]
  where
    bnds = bounds img
    -- Sobel kernels
    gx (i,j) =   (lookup (i-1,j+1) - lookup (i-1,j-1))
              + 2*(lookup (i ,j+1) - lookup (i ,j-1))
              +   (lookup (i+1,j+1) - lookup (i+1,j-1))
    gy (i,j) =   (lookup (i-1,j-1) - lookup (i+1,j-1))
              + 2*(lookup (i-1,j ) - lookup (i+1,j ))
              +   (lookup (i-1,j+1) - lookup (i+1,j+1))
    lookup idx = if inRange bnds idx then img ! idx else 0.0
    mag idx = sqrt (gx idx ** 2 + gy idx ** 2)

-- | Extract a binary sketch by thresholding the gradient magnitude.
extractSketch :: SketchParams -> Image -> Image
extractSketch sp img = array (bounds img)
  [ (idx, if gradientMagnitude img ! idx >= spThreshold sp then 1.0 else 0.0)
  | idx <- indices img ]
