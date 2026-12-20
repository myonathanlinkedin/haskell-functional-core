module Engine where

import Types
import qualified Data.Map.Strict as Map
import Data.List (sortOn, foldl')
import Data.Maybe (fromMaybe)

-- | Predict a quality score for a vector.
--   Here we use the normalized L1 norm as a simple proxy.
qualityPredict :: Vector -> Double
qualityPredict [] = 0.0
qualityPredict v  = (sum (map abs v)) / fromIntegral (length v)

-- | Compress a vector based on its quality.
--   Higher quality retains more elements; lower quality truncates more aggressively.
compressVector :: Double -> Vector -> Vector
compressVector q v
  | null v    = []
  | otherwise = take n v
  where
    -- Retain at least 1 element, at most the full length.
    n = max 1 (floor (q * fromIntegral (length v)))

-- | Insert a new KV entry into the cache, computing its quality.
insertKV :: Token -> Vector -> KVCache -> KVCache
insertKV t vec cache = Map.insert t entry cache
  where
    entry = KVEntry
      { keToken       = t
      , keValue       = vec
      , keQuality     = qualityPredict vec
      , keAccessCount = 0
      }

-- | Retrieve a vector from the cache, incrementing its access count.
retrieveKV :: Token -> KVCache -> (Maybe Vector, KVCache)
retrieveKV t cache = case Map.lookup t cache of
  Nothing -> (Nothing, cache)
  Just e  -> (Just (keValue e), Map.insert t e{keAccessCount = keAccessCount e + 1} cache)

-- | Compress entries whose quality falls below a given threshold.
compressKV :: Double -> KVCache -> KVCache
compressKV threshold = Map.mapMaybe compressIfNeeded
  where
    compressIfNeeded e
      | keQuality e < threshold =
          let newVec   = compressVector (keQuality e) (keValue e)
              newQual  = qualityPredict newVec
          in Just e{keValue = newVec, keQuality = newQual}
      | otherwise = Just e

-- | Evict entries when the cache exceeds a capacity.
--   Eviction priority is the lowest (quality * accessCount) product.
evictIfNeeded :: Int -> KVCache -> KVCache
evictIfNeeded capacity cache
  | Map.size cache <= capacity = cache
  | otherwise = foldl' (\c (k,_) -> Map.delete k c) cache evictList
  where
    excess   = Map.size cache - capacity
    scored   = [ (k, keQuality e * fromIntegral (keAccessCount e))
               | (k, e) <- Map.toList cache ]
    sorted   = sortOn snd scored               -- ascending score = low priority first
    evictList = take excess sorted
