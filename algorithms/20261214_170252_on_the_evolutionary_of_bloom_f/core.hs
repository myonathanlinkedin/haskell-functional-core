module Bloom (
    BloomFilter,
    empty,
    add,
    member,
    countElements,
    theoreticalFPR,
    empiricalFPR
) where

import Data.Bits (Bits(..), popCount, (.&.), (.|.), shiftR, xor)
import Data.Word (Word64)

-- | Pure Bloom filter representation.
data BloomFilter = BF {
    size      :: !Int,    -- ^ Number of bits (m)
    hashCount :: !Int,    -- ^ Number of hash functions (k)
    bits      :: !Integer,-- ^ Bit array stored as an Integer
    elemCount :: !Int     -- ^ Number of inserted elements (n)
} deriving (Eq, Show)

-- | Create an empty Bloom filter with given size (m) and number of hash functions (k).
empty :: Int -> Int -> BloomFilter
empty m k
    | m <= 0    = error "Bloom filter size must be positive"
    | k <= 0    = error "Number of hash functions must be positive"
    | otherwise = BF m k 0 0

-- | Add an element to the filter, returning a new filter.
add :: BloomFilter -> Word64 -> BloomFilter
add bf x = bf { bits = newBits, elemCount = elemCount bf + 1 }
  where
    idxs    = hashIndices (size bf) (hashCount bf) x
    newBits = foldl setBit (bits bf) idxs

-- | Test whether an element is possibly in the filter.
member :: BloomFilter -> Word64 -> Bool
member bf x = all testIdx idxs
  where
    idxs    = hashIndices (size bf) (hashCount bf) x
    testIdx i = testBit (bits bf) i

-- | Return the number of inserted elements (n).
countElements :: BloomFilter -> Int
countElements = elemCount

-- | Theoretical false‑positive probability after n insertions:
--   (1 - e^{-k n / m})^{k}
theoreticalFPR :: BloomFilter -> Double
theoreticalFPR bf = (1 - exp (-k * n / m)) ** k
  where
    m = fromIntegral (size bf) :: Double
    k = fromIntegral (hashCount bf) :: Double
    n = fromIntegral (elemCount bf) :: Double

-- | Empirical false‑positive rate measured on a sample of random elements.
--   The caller supplies a deterministic random generator seed.
empiricalFPR :: BloomFilter -> Int -> Int -> Double
empiricalFPR bf sampleSize seed
    | sampleSize <= 0 = error "Sample size must be positive"
    | otherwise       = fromIntegral falsePos / fromIntegral sampleSize
  where
    -- Generate a list of candidate values that are *not* in the filter.
    candidates = take sampleSize $ filter (not . member bf) $ randomWord64s seed
    falsePos   = length $ filter (member bf) candidates

-- ----------------------------------------------------------------------
-- Internal helpers

-- | Generate k hash indices in the range [0, m-1] using double hashing.
hashIndices :: Int -> Int -> Word64 -> [Int]
hashIndices m k x = [ fromIntegral ((h1 + fromIntegral i * h2) `mod` fromIntegral m) | i <- [0..k-1] ]
  where
    h1 = splitmix64 x
    h2 = splitmix64 (x `xor` 0xdeadbeefdeadbeef)

-- | SplitMix64 hash function (pure, deterministic).
splitmix64 :: Word64 -> Word64
splitmix64 z0 = z3 `xor` (z3 `shiftR` 31)
  where
    z1 = z0 + 0x9e3779b97f4a7c15
    z2 = (z1 `xor` (z1 `shiftR` 30)) * 0xbf58476d1ce4e5b9
    z3 = (z2 `xor` (z2 `shiftR` 27)) * 0x94d049bb133111eb

-- | Infinite deterministic stream of Word64 values using SplitMix64.
randomWord64s :: Int -> [Word64]
randomWord64s seed = tail $ iterate splitmix64 (fromIntegral seed)
-}
