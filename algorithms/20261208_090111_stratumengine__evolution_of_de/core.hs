module Core (
    StratumEngine,
    empty,
    insert,
    get,
    getPriority,
    delete,
    promote,
    demote,
    highest,
    toList
) where

import qualified Data.Map.Strict as M
import Prelude hiding (lookup)

-- | Pure immutable key‑value store where each entry carries a non‑negative priority.
--   Lower numeric priority means higher importance.
type StratumEngine k v = M.Map k (v, Int)

-- | The empty store.
empty :: StratumEngine k v
empty = M.empty

-- | Insert a key with its value and priority. Overwrites any existing entry.
insert :: Ord k => k -> v -> Int -> StratumEngine k v -> StratumEngine k v
insert k v p = M.insert k (v, max 0 p)

-- | Retrieve the value associated with a key, if present.
get :: Ord k => k -> StratumEngine k v -> Maybe v
get k = fmap fst . M.lookup k

-- | Retrieve the priority of a key, if present.
getPriority :: Ord k => k -> StratumEngine k v -> Maybe Int
getPriority k = fmap snd . M.lookup k

-- | Remove a key from the store.
delete :: Ord k => k -> StratumEngine k v -> StratumEngine k v
delete = M.delete

-- | Promote a key by decreasing its priority (making it more important).
--   The priority never goes below zero.
promote :: Ord k => k -> Int -> StratumEngine k v -> StratumEngine k v
promote k delta se = case M.lookup k se of
    Just (v,p) -> M.insert k (v, max 0 (p - delta)) se
    Nothing    -> se

-- | Demote a key by increasing its priority (making it less important).
demote :: Ord k => k -> Int -> StratumEngine k v -> StratumEngine k v
demote k delta se = case M.lookup k se of
    Just (v,p) -> M.insert k (v, p + delta) se
    Nothing    -> se

-- | Return the entry with the smallest priority (i.e. highest importance).
--   In case of ties the lexicographically smallest key is chosen.
highest :: Ord k => StratumEngine k v -> Maybe (k, v, Int)
highest se
    | M.null se = Nothing
    | otherwise = Just $ let (k,(v,p)) = foldr1 minByPriority (M.toList se)
                         in (k, v, p)
  where
    minByPriority (k1,(v1,p1)) (k2,(v2,p2))
        | p1 < p2   = (k1,(v1,p1))
        | p1 > p2   = (k2,(v2,p2))
        | otherwise = if k1 <= k2 then (k1,(v1,p1)) else (k2,(v2,p2))

-- | Convert the whole store to a list of (key, value, priority) triples.
toList :: StratumEngine k v -> [(k, v, Int)]
toList se = [(k, v, p) | (k,(v,p)) <- M.toList se]
