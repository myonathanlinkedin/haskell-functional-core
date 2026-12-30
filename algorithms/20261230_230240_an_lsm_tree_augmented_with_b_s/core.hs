module Core where

import Data.List (sortBy, insertBy, find, deleteBy)
import Data.Maybe (listToMaybe)

-- | B+ tree node. Order 4: leaf capacity 3, internal capacity 3.
data BPTree k v
    = Leaf [(k,v)]                     -- ^ sorted key-value pairs
    | Node [k] [BPTree k v]            -- ^ keys and child pointers
    deriving (Show, Eq)

-- | LSM tree: in-memory component (sorted list), disk component (B+ tree), threshold.
data LSMTree k v = LSM
    { inMem    :: [(k,v)]   -- ^ sorted by key
    , disk     :: BPTree k v
    , threshold :: Int
    } deriving (Show, Eq)

-- | Create an empty LSM tree with given threshold.
emptyLSM :: Int -> LSMTree k v
emptyLSM t = LSM [] (Leaf []) t

-- ---------- In-memory component ----------
-- Insert into sorted list, replacing if key exists.
insertInMem :: Ord k => k -> v -> [(k,v)] -> [(k,v)]
insertInMem key val xs =
    let xs' = filter (\(k,_) -> k /= key) xs
    in insertBy cmp (key,val) xs'
  where cmp (k1,_) (k2,_) = compare k1 k2

-- ---------- B+ tree ----------
-- Search in B+ tree.
bptSearch :: Ord k => k -> BPTree k v -> Maybe v
bptSearch key (Leaf kvs) = lookup key kvs
bptSearch key (Node ks cs) =
    let idx = length (takeWhile (< key) ks)
    in bptSearch key (cs !! idx)

-- Insert into B+ tree, returning new tree.
bptInsert :: Ord k => k -> v -> BPTree k v -> BPTree k v
bptInsert key val (Leaf kvs) =
    let kvs' = insertBy cmp (key,val) kvs
    in if length kvs' <= 3
       then Leaf kvs'
       else splitLeaf kvs'
  where cmp (k1,_) (k2,_) = compare k1 k2
bptInsert key val (Node ks cs) =
    let idx = length (takeWhile (< key) ks)
        child = cs !! idx
        child' = bptInsert key val child
    in case child' of
        Leaf _ | length (extractLeaf child') > 3 ->
            let (left,right,midKey) = splitLeaf (extractLeaf child')
                newKs = insertBy cmp midKey ks
                newCs = replaceAt idx (Leaf left) (replaceAt idx (Leaf right) cs)
            in Node newKs newCs
        _ -> Node ks cs
  where cmp k1 k2 = compare k1 k2
        extractLeaf (Leaf kvs) = kvs
        extractLeaf _ = error "Expected leaf"
        replaceAt i x xs = take i xs ++ [x] ++ drop (i+1) xs

-- Split a leaf node into two leaves and return (left, right, middle key).
splitLeaf :: [(k,v)] -> ([(k,v)], [(k,v)], k)
splitLeaf kvs =
    let (left, right) = splitAt 2 kvs
        midKey = fst (head right)
    in (left, tail right, midKey)

-- ---------- LSM tree operations ----------
-- Insert key-value pair.
insertLSM :: Ord k => k -> v -> LSMTree k v -> LSMTree k v
insertLSM key val lsm =
    let inMem' = insertInMem key val (inMem lsm)
        lsm' = lsm { inMem = inMem' }
    in if length inMem' >= threshold lsm
       then flushLSM lsm'
       else lsm'

-- Flush in-memory component to disk.
flushLSM :: Ord k => LSMTree k v -> LSMTree k v
flushLSM lsm =
    let disk' = foldl (\t (k,v) -> bptInsert k v t) (disk lsm) (inMem lsm)
    in lsm { inMem = [], disk = disk' }

-- Search for a key.
searchLSM :: Ord k => k -> LSMTree k v -> Maybe v
searchLSM key lsm =
    case lookup key (inMem lsm) of
        Just v  -> Just v
        Nothing -> bptSearch key (disk lsm)

-- ---------- Utility ----------
-- Replace element at index in list.
replaceAt :: Int -> a -> [a] -> [a]
replaceAt i x xs = take i xs ++ [x] ++ drop (i+1) xs
