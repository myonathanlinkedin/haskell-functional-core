module Types where

import qualified Data.Map.Strict as Map

-- | Token identifier for a KV entry.
type Token = Int

-- | Simple vector representation.
type Vector = [Double]

-- | KV entry storing the key, its vector value, a quality metric, and access count.
data KVEntry = KVEntry
  { keToken       :: Token
  , keValue       :: Vector
  , keQuality     :: Double
  , keAccessCount :: Int
  } deriving (Show, Eq)

-- | The KV cache is a map from Token to KVEntry.
type KVCache = Map.Map Token KVEntry
