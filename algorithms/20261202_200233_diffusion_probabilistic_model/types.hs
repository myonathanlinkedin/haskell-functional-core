module Types where

import Data.Array (Array, Ix)

-- | Basic pixel intensity, normalized between 0.0 and 1.0
type Pixel = Double

-- | Two‑dimensional image stored as an immutable array.
--   Index is (row, column) with 0‑based coordinates.
type Image = Array (Int, Int) Pixel

-- | Parameters controlling the diffusion process.
data DiffusionParams = DiffusionParams
  { dpIterations :: Int      -- ^ Number of diffusion steps to perform
  , dpAlpha      :: Double   -- ^ Mixing factor (0 < alpha <= 1)
  } deriving (Show, Eq)

-- | Parameters for sketch extraction.
data SketchParams = SketchParams
  { spThreshold :: Double    -- ^ Gradient magnitude threshold (0..1)
  } deriving (Show, Eq)
