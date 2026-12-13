module Core (
    Graph(..),
    emptyGraph,
    addEdge,
    fromEdgeList,
    adjacent,
    hasClique,
    isTriangleFree,
    maximumTriangleFreeInducedSubgraph
) where

import qualified Data.Set as S
import Data.Set (Set)
import Data.List (subsequences, sortBy)
import Data.Ord (comparing)

-- | Simple undirected graph without self‑loops.
data Graph = Graph {
    order :: Int,               -- ^ Number of vertices (0 .. order-1)
    edges :: Set (Int,Int)      -- ^ Edge set, stored with (min u v, max u v)
} deriving (Eq, Show)

emptyGraph :: Int -> Graph
emptyGraph n = Graph n S.empty

-- | Insert an undirected edge (u,v) into a graph.
addEdge :: Int -> Int -> Graph -> Graph
addEdge u v g
    | u == v = g
    | otherwise = g { edges = S.insert (min u v, max u v) (edges g) }

-- | Build a graph from a list of edges.
fromEdgeList :: Int -> [(Int,Int)] -> Graph
fromEdgeList n = foldr (uncurry addEdge) (emptyGraph n)

-- | Test adjacency.
adjacent :: Graph -> Int -> Int -> Bool
adjacent g u v = S.member (min u v, max u v) (edges g)

-- | Detect a clique of size k using a simple combinatorial check.
hasClique :: Graph -> Int -> Bool
hasClique g k
    | k <= 1 = True
    | k > order g = False
    | otherwise = any isClique (combinations k [0 .. order g - 1])
  where
    isClique vs = all (\(x,y) -> adjacent g x y) [(a,b) | a <- vs, b <- vs, a < b]

-- | Helper: all k‑combinations of a list.
combinations :: Int -> [a] -> [[a]]
combinations 0 _  = [[]]
combinations _ [] = []
combinations k (x:xs) = map (x:) (combinations (k-1) xs) ++ combinations k xs

-- | Check whether the induced subgraph on a vertex set is triangle‑free.
isTriangleFree :: Graph -> Set Int -> Bool
isTriangleFree g vs = not $ any isTri (triples (S.toList vs))
  where
    isTri [a,b,c] = adjacent g a b && adjacent g a c && adjacent g b c
    isTri _       = False
    triples lst = filter ((==3) . length) $ subsequences lst

-- | Branch‑and‑bound search for a maximum triangle‑free induced subgraph.
maximumTriangleFreeInducedSubgraph :: Graph -> Set Int
maximumTriangleFreeInducedSubgraph g = go orderedVerts S.empty 0 S.empty
  where
    -- Vertices ordered by decreasing degree – improves pruning.
    deg v = length [ w | w <- [0 .. order g - 1], adjacent g v w ]
    orderedVerts = map fst $ sortBy (comparing (Down . snd))
                    [(v, deg v) | v <- [0 .. order g - 1]]

    total = length orderedVerts

    go :: [Int] -> Set Int -> Int -> Set Int -> Set Int
    go [] cur _ best = if S.size cur > S.size best then cur else best
    go (v:vs) cur curSize best
        | curSize + length (v:vs) <= S.size best = best   -- prune
        | otherwise =
            let -- Try including v if it does not create a triangle.
                incBest = if canAdd v cur
                          then go vs (S.insert v cur) (curSize+1) best
                          else best
                -- Try excluding v.
                excBest = go vs cur curSize incBest
            in excBest

    canAdd :: Int -> Set Int -> Bool
    canAdd v cur = not $ any (\u -> any (\w -> adjacent g u w && adjacent g v u && adjacent g v w)
                                         (S.toList cur)) (S.toList cur)

    -- Helper for ordering.
    newtype Down a = Down a deriving (Eq, Ord)
    instance Ord a => Ord (Down a) where
        compare (Down x) (Down y) = compare y x
