module Core (Bloom(..), empty, fromList, insert, member, union) where

import Data.Bits (Bits(..), (.|.), (.&.))
import Data.List (foldl')

-- | A pure Bloom filter for elements of type Int.
--   'size' is the number of bits in the filter (must be > 0).
--   'hashCount' is the number of hash functions (must be > 0).
--   'bits' stores the bit vector as an Integer where the least
--   significant bit corresponds to index 0.
data Bloom = Bloom
  { size      :: !Int      -- ^ Number of bits
  , hashCount :: !Int      -- ^ Number of hash functions
  , bits      :: !Integer  -- ^ Bit vector
  } deriving (Eq, Show)

-- | Create an empty Bloom filter.
empty :: Int      -- ^ Desired size (number of bits, >0)
      -> Int      -- ^ Number of hash functions (>0)
      -> Bloom
empty m k
  | m <= 0    = error "Bloom.empty: size must be > 0"
  | k <= 0    = error "Bloom.empty: hashCount must be > 0"
  | otherwise = Bloom m k 0

-- | Build a Bloom filter from a list of Ints.
fromList :: Int      -- ^ Size
         -> Int      -- ^ Hash count
         -> [Int]    -- ^ Elements to insert
         -> Bloom
fromList m k xs = foldl' insert (empty m k) xs

-- | Insert an element into the Bloom filter.
insert :: Bloom -> Int -> Bloom
insert bf@(Bloom m k b) x = bf { bits = foldl' setBit b positions }
  where
    positions = bloomPositions m k x
    setBit acc pos = acc .|. bit pos

-- | Test whether an element is possibly in the Bloom filter.
--   Returns True if the element may be present, False if it is definitely absent.
member :: Bloom -> Int -> Bool
member (Bloom m k b) x = all testBit positions
  where
    positions = bloomPositions m k x
    testBit pos = (b .&. bit pos) /= 0

-- | Union of two Bloom filters with identical parameters.
--   The resulting filter contains all elements that were possibly in either input.
union :: Bloom -> Bloom -> Bloom
union (Bloom m1 k1 b1) (Bloom m2 k2 b2)
  | m1 /= m2  = error "Bloom.union: size mismatch"
  | k1 /= k2  = error "Bloom.union: hashCount mismatch"
  | otherwise = Bloom m1 k1 (b1 .|. b2)

-- Internal: compute the k hash positions for a given element.
bloomPositions :: Int -> Int -> Int -> [Int]
bloomPositions m k x = [ (h1 + i * h2) `mod` m | i <- [0 .. k-1] ]
  where
    h1 = hash1 x m
    h2 = hash2 x m

-- Simple deterministic hash functions.
hash1 :: Int -> Int -> Int
hash1 v m = (v * 0x5bd1e995) `mod` m

hash2 :: Int -> Int -> Int
hash2 v m = (v * 0x27d4eb2d) `mod` m
