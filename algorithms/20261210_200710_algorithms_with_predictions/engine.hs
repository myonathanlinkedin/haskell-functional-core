module Engine
  ( linearRegression
  ) where

import Types
import Data.Maybe (listToMaybe)

-- | Compute the ordinary least‑squares linear regression for a non‑empty list of points.
-- Returns 'Nothing' if fewer than two distinct points are supplied (regression undefined).
linearRegression :: [Point] -> Maybe Predictor
linearRegression pts
  | length distinctPts < 2 = Nothing
  | denominator == 0       = Nothing   -- vertical line (all x equal) – undefined slope
  | otherwise              = Just $ linearPredictor slope intercept
  where
    -- Remove duplicate points to avoid degenerate zero‑variance cases.
    distinctPts = removeDuplicates pts

    n          = fromIntegral (length distinctPts) :: Double
    sumX       = sum (map px distinctPts)
    sumY       = sum (map py distinctPts)
    sumXY      = sum (map (\p -> px p * py p) distinctPts)
    sumX2      = sum (map (\p -> let x = px p in x * x) distinctPts)

    denominator = n * sumX2 - sumX * sumX
    slope      = (n * sumXY - sumX * sumY) / denominator
    intercept  = (sumY - slope * sumX) / n

-- | Remove exact duplicate points from a list.
removeDuplicates :: [Point] -> [Point]
removeDuplicates = foldr insertIfNew []
  where
    insertIfNew p acc
      | p `elem` acc = acc
      | otherwise    = p : acc
