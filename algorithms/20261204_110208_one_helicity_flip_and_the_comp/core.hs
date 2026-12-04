module Core (
    Momentum,
    Helicity(..),
    amplitudeGluon
) where

import Data.Complex (Complex(..))
import Data.List (foldl')
import qualified Data.Vector as V

-- | 4‑momentum represented as (E, px, py, pz)
type Momentum = (Double, Double, Double, Double)

-- | Helicity of a massless particle: Positive (+) or Negative (−)
data Helicity = Pos | Neg deriving (Eq, Show)

-- | Euclidean dot product of two 4‑vectors (Minkowski metric with signature (+,−,−,−))
dot :: Momentum -> Momentum -> Double
dot (e1,x1,y1,z1) (e2,x2,y2,z2) = e1*e2 - x1*x2 - y1*y2 - z1*z2

-- | Mandelstam invariant s_{ij} = (p_i - p_j)^2
mandelstam :: Momentum -> Momentum -> Double
mandelstam pi pj = dot (sub pi pj) (sub pi pj)
  where
    sub (e1,x1,y1,z1) (e2,x2,y2,z2) = (e1-e2, x1-x2, y1-y2, z1-z2)

-- | A very crude surrogate for the holomorphic spinor product ⟨ij⟩.
--   For testing we use the positive square‑root of the Mandelstam invariant,
--   lifted to the complex plane (imaginary part zero).  This satisfies
--   ⟨ij⟩ = ⟨ji⟩ and is non‑negative for physical (time‑like) separations.
angle :: Momentum -> Momentum -> Complex Double
angle pi pj = let s = mandelstam pi pj
                 v = if s < 0 then 0 else sqrt s
              in v :+ 0

-- | Compute the colour‑ordered tree‑level gluon amplitude using the
--   Parke‑Taylor formula.  The input list must be ordered cyclically.
--   If the helicity configuration does not contain exactly two negative
--   helicities the amplitude is defined to be zero (the well‑known
--   “all‑plus” and “single‑minus” amplitudes vanish).
amplitudeGluon :: [(Momentum, Helicity)] -> Complex Double
amplitudeGluon xs
    | negCount /= 2 = 0 :+ 0
    | otherwise     = numerator / denominator
  where
    n = length xs
    -- indices of the two negative‑helicity legs (0‑based)
    negIdx = [i | (i,(_,h)) <- zip [0..] xs, h == Neg]
    [rIdx, sIdx] = negIdx
    momenta = V.fromList (map fst xs)

    -- ⟨r s⟩⁴ in the numerator
    numerator = (angle (mom rIdx) (mom sIdx)) ^ 4

    -- product ⟨1 2⟩⟨2 3⟩…⟨n 1⟩ in the denominator
    denominator = foldl' (*) (1 :+ 0) [ angle (mom i) (mom ((i+1) `mod` n))
                                      | i <- [0..n-1] ]

    mom i = momenta V.! i
    negCount = length negIdx
