module Core (
    Vertex,
    Edge,
    Fingerprint,
    initFingerprint,
    addEdge,
    fingerprintValue,
    areIsomorphic,
    streamEdges,
    graphFromEdges
) where

import Data.Bits (shiftR, xor)
import Data.List (foldl')
import qualified Data.Map.Strict as Map

-- | Vertex identifier (0‑based)
type Vertex = Int

-- | Undirected edge (u,v) with u <= v
type Edge = (Vertex, Vertex)

-- | Internal representation of a graph fingerprint.
--   The hash is computed modulo a large prime.
data Fingerprint = FP {
    prime   :: Integer,          -- ^ Modulus (large prime)
    hashVal :: Integer,          -- ^ Current hash value
    weights :: Map.Map Vertex Integer -- ^ Vertex weights (deterministic)
} deriving (Show, Eq)

-- | A fixed 61‑bit prime (2^61‑1) suitable for fast modular reduction.
prime61 :: Integer
prime61 = 2305843009213693951  -- 2^61 - 1, Mersenne prime

-- | Deterministic pseudo‑random weight generator.
--   Uses a simple splitmix64 style mixing function.
mix64 :: Word64 -> Word64
mix64 z0 = let
    z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
    z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
    z3 = z2 `xor` (z2 `shiftR` 31)
    in z3

-- | Convert a Word64 to Integer in the range [0,prime61).
weightFromVertex :: Vertex -> Integer
weightFromVertex v = fromIntegral (mix64 (fromIntegral v + 0x9e3779b97f4a7c15) .&. 0x7FFFFFFFFFFFFFFF) `mod` prime61

-- | Initialise a fingerprint for a graph with a given number of vertices.
--   All vertex weights are pre‑computed deterministically.
initFingerprint :: Int -> Fingerprint
initFingerprint n = FP {
    prime = prime61,
    hashVal = 0,
    weights = Map.fromList [(v, weightFromVertex v) | v <- [0 .. n-1]]
}

-- | Add an undirected edge to the fingerprint.
--   The contribution of an edge (u,v) is w_u * w_v (mod prime).
addEdge :: Fingerprint -> Edge -> Fingerprint
addEdge fp (u0, v0) = fp { hashVal = newHash }
  where
    (u, v) = if u0 <= v0 then (u0, v0) else (v0, u0)
    wU = Map.findWithDefault 0 u (weights fp)
    wV = Map.findWithDefault 0 v (weights fp)
    contrib = (wU * wV) `mod` prime fp
    newHash = (hashVal fp + contrib) `mod` prime fp

-- | Retrieve the raw hash value (useful for testing).
fingerprintValue :: Fingerprint -> Integer
fingerprintValue = hashVal

-- | Compare two fingerprints for equality.
--   If the underlying vertex sets differ, the function returns False.
areIsomorphic :: Fingerprint -> Fingerprint -> Bool
areIsomorphic fp1 fp2 = hashVal fp1 == hashVal fp2 && weights fp1 == weights fp2

-- | Stream a list of edges into a fingerprint.
streamEdges :: Fingerprint -> [Edge] -> Fingerprint
streamEdges = foldl' addEdge

-- | Helper to build a fingerprint directly from a list of edges.
graphFromEdges :: Int -> [Edge] -> Fingerprint
graphFromEdges n es = streamEdges (initFingerprint n) es
