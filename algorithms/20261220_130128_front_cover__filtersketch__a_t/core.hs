module Core
  ( FilterSketch
  , emptyFilterSketch
  , insertFS
  , entropyFS
  , exactEntropy
  ) where

import Prelude hiding (lookup)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.List (foldl')
import Data.Maybe (fromMaybe)
import Data.Bits (shiftR, xor)

-- Simple deterministic hash for Int using multiplicative hashing
hashInt :: Int -> Int -> Int -> Int
hashInt a b x = ((a * x + b) `xor` (x `shiftR` 16)) .&. 0x7fffffff

-- Count-Min Sketch ---------------------------------------------------------

data CountMinSketch = CountMinSketch
  { cmsWidth  :: Int               -- number of columns
  , cmsDepth  :: Int               -- number of rows
  , cmsTable  :: [[Int]]           -- depth rows of counters
  , cmsHashes :: [(Int,Int)]       -- (a,b) per row, a odd >0
  }

prime :: Int
prime = 2147483647  -- a large Mersenne prime (2^31-1)

emptyCMS :: Int -> Int -> CountMinSketch
emptyCMS w d = CountMinSketch w d table hashes
  where
    table  = replicate d (replicate w 0)
    hashes = [(2*i+1, 2*i+3) | i <- [0..d-1]]  -- simple deterministic seeds

-- Increment the counter at (row, col) in a matrix
incAt :: Int -> Int -> [[Int]] -> [[Int]]
incAt row col tbl = zipWith updRow [0..] tbl
  where
    updRow i r
      | i == row  = zipWith updCol [0..] r
      | otherwise = r
    updCol j v
      | j == col  = v + 1
      | otherwise = v

updateCMS :: CountMinSketch -> Int -> CountMinSketch
updateCMS cms x = cms { cmsTable = newTable }
  where
    w = cmsWidth cms
    hs = cmsHashes cms
    rows = zip [0..] hs
    newTable = foldl' upd (cmsTable cms) rows
    upd tbl (i,(a,b)) =
      let col = (hashInt a b x) `mod` w
      in incAt i col tbl

queryCMS :: CountMinSketch -> Int -> Int
queryCMS cms x = minimum estimates
  where
    w = cmsWidth cms
    hs = cmsHashes cms
    tbl = cmsTable cms
    estimates = [ (tbl !! i) !! ((hashInt a b x) `mod` w)
                | (i,(a,b)) <- zip [0..] hs ]

-- FilterSketch --------------------------------------------------------------

data FilterSketch = FilterSketch
  { fsThreshold :: Int                 -- count at which an item becomes "heavy"
  , fsHeavy     :: Map.Map Int Int     -- exact counts for heavy items
  , fsSketch    :: CountMinSketch      -- underlying CMS for all items
  , fsObserved  :: Set.Set Int         -- set of all distinct items seen
  , fsTotal     :: Int                 -- total number of insertions
  }

emptyFilterSketch :: Int -> Int -> Int -> FilterSketch
emptyFilterSketch threshold width depth = FilterSketch
  { fsThreshold = threshold
  , fsHeavy     = Map.empty
  , fsSketch    = emptyCMS width depth
  , fsObserved  = Set.empty
  , fsTotal     = 0
  }

-- Insert a single item (represented as Int) into the sketch
insertFS :: FilterSketch -> Int -> FilterSketch
insertFS fs x = promoteIfNeeded fsAfterInsert
  where
    total' = fsTotal fs + 1
    observed' = Set.insert x (fsObserved fs)

    -- Update heavy map or sketch depending on current status
    (heavy', sketch') =
      case Map.lookup x (fsHeavy fs) of
        Just cnt -> (Map.insert x (cnt+1) (fsHeavy fs), fsSketch fs)
        Nothing  -> (fsHeavy fs, updateCMS (fsSketch fs) x)

    fsAfterInsert = fs { fsHeavy = heavy'
                       , fsSketch = sketch'
                       , fsObserved = observed'
                       , fsTotal = total'
                       }

    -- If the estimated count reaches the threshold, promote to heavy
    promoteIfNeeded f =
      case Map.lookup x (fsHeavy f) of
        Just _  -> f  -- already heavy
        Nothing ->
          let est = queryCMS (fsSketch f) x
          in if est >= fsThreshold f
                then f { fsHeavy = Map.insert x est (fsHeavy f) }
                else f

-- Retrieve the (approximate) count of an item
countFS :: FilterSketch -> Int -> Int
countFS fs x = case Map.lookup x (fsHeavy fs) of
                 Just cnt -> cnt
                 Nothing  -> queryCMS (fsSketch fs) x

-- Compute Shannon entropy (base 2) using the sketch
entropyFS :: FilterSketch -> Double
entropyFS fs
  | n == 0    = 0.0
  | otherwise = negate . sum $ map term (Set.toList (fsObserved fs))
  where
    n = fromIntegral (fsTotal fs) :: Double
    term x =
      let c = fromIntegral (countFS fs x) :: Double
          p = c / n
      in if p == 0 then 0 else p * logBase 2 p

-- Helper: exact entropy from a concrete frequency map (used for testing)
exactEntropy :: [(Int,Int)] -> Double
exactEntropy xs
  | total == 0 = 0.0
  | otherwise  = negate . sum $ map term xs
  where
    total = fromIntegral (sum (map snd xs)) :: Double
    term (_,cnt) =
      let p = fromIntegral cnt / total
      in if p == 0 then 0 else p * logBase 2 p
