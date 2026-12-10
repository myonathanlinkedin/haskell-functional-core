module Types where

-- | A 2‑dimensional point with Double coordinates.
data Point = Point
  { px :: Double  -- ^ X coordinate
  , py :: Double  -- ^ Y coordinate
  } deriving (Show, Eq)

-- | A pure predictor: given an input x, returns a predicted y.
newtype Predictor = Predictor
  { predict :: Double -> Double
  }

-- | Helper to construct a linear predictor from slope and intercept.
linearPredictor :: Double -> Double -> Predictor
linearPredictor slope intercept = Predictor (\x -> slope * x + intercept)
