module Engine (kDyckEditDistance) where

import Types (Distance)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)

-- | Compute the edit distance between two strings, but stop as soon as the
-- distance exceeds the supplied bound @k@.  The algorithm is a deterministic
-- implementation of Myers' O(ND) edit‑distance algorithm, which runs in
-- O(n) + \tilde O(k³) time for strings of length @n@ when the distance is
-- bounded by @k@.
--
-- Returns @Just d@ when the distance @d ≤ k@, otherwise @Nothing@.
kDyckEditDistance :: Int      -- ^ Maximum distance to explore (k)
                  -> String   -- ^ Source string
                  -> String   -- ^ Target string
                  -> Maybe Distance
kDyckEditDistance k a b
    | k < 0     = Nothing
    | otherwise = search 0 initialV
  where
    n = length a
    m = length b

    -- Initial V map: for D = 0 the only diagonal is 0 with x = 0.
    initialV :: M.Map Int Int
    initialV = M.singleton 0 0

    -- | Perform the Myers search for increasing edit distances D.
    search :: Int -> M.Map Int Int -> Maybe Distance
    search d v
        | d > k = Nothing
        | otherwise =
            let v' = step d v
                x  = fromMaybe 0 (M.lookup d v')
            in if x >= n && (x - d) >= m
               then Just d
               else search (d + 1) v'

    -- | One iteration of Myers' algorithm: given current D and V,
    -- compute the next V' for D+1.
    step :: Int -> M.Map Int Int -> M.Map Int Int
    step d v = M.fromList [ (k, furthestX k) | k <- diagonals ]
      where
        diagonals = [ -d, -d+2 .. d ]  -- only same parity as d

        furthestX :: Int -> Int
        furthestX k =
            let -- Choose the better predecessor diagonal.
                xPrev
                  | k == -d = fromMaybe 0 (M.lookup (k + 1) v)          -- insertion
                  | k ==  d = (fromMaybe 0 (M.lookup (k - 1) v)) + 1   -- deletion
                  | otherwise =
                      let xIns = fromMaybe 0 (M.lookup (k + 1) v)      -- insertion
                          xDel = (fromMaybe 0 (M.lookup (k - 1) v)) + 1 -- deletion
                      in if xIns > xDel then xIns else xDel
                yPrev = xPrev - k
                (xSnake, _) = snake xPrev yPrev
            in xSnake

        -- | Advance diagonally (the "snake") while characters match.
        snake :: Int -> Int -> (Int, Int)
        snake x y
            | x < n && y < m && a !! x == b !! y = snake (x + 1) (y + 1)
            | otherwise = (x, y)
