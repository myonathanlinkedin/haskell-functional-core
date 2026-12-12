module Core where

import qualified Data.Set as Set
import Data.Set (Set)

-- | Basic types
type Vertex = Int
type Edge   = (Vertex, Vertex)   -- invariant: first < second

-- | Graph data structure: set of vertices and set of edges.
data Graph = Graph
  { vertices :: Set Vertex
  , edges    :: Set Edge
  } deriving (Eq, Show)

-- | Normalise an edge so that the smaller vertex comes first.
normEdge :: (Vertex, Vertex) -> Edge
normEdge (a,b) = if a <= b then (a,b) else (b,a)

-- | Construct a graph from a list of (undirected) edges.
mkGraph :: [(Vertex, Vertex)] -> Graph
mkGraph es = Graph vs esSet
  where
    esNorm = map normEdge es
    esSet  = Set.fromList esNorm
    vs     = Set.unions $ map (\(x,y) -> Set.fromList [x,y]) esNorm

-- | Symmetric difference of two sets.
symDiff :: Ord a => Set a -> Set a -> Set a
symDiff a b = (a `Set.union` b) `Set.difference` (a `Set.intersection` b)

-- | Strong graph distance: size of the symmetric difference of edge sets.
strongDistance :: Graph -> Graph -> Int
strongDistance g1 g2 = Set.size $ symDiff (edges g1) (edges g2)

-- | Remove isolated vertices (degree 0) from a graph.
removeIsolated :: Graph -> Graph
removeIsolated g = Graph vs' (edges g)
  where
    incidentVs = Set.unions $ map (\(x,y) -> Set.fromList [x,y]) (Set.toList $ edges g)
    vs' = incidentVs

-- | Weak graph distance: strong distance after discarding isolated vertices.
weakDistance :: Graph -> Graph -> Int
weakDistance g1 g2 = strongDistance (removeIsolated g1) (removeIsolated g2)

-- | Bounded version of strong distance. Returns Nothing if distance exceeds bound.
strongDistanceBounded :: Int -> Graph -> Graph -> Maybe Int
strongDistanceBounded bound g1 g2
  | d > bound = Nothing
  | otherwise = Just d
  where
    d = strongDistance g1 g2

-- | Bounded version of weak distance.
weakDistanceBounded :: Int -> Graph -> Graph -> Maybe Int
weakDistanceBounded bound g1 g2
  | d > bound = Nothing
  | otherwise = Just d
  where
    d = weakDistance g1 g2

-- | Compute distances restricted to a parameter set of vertices.
distanceOnParam :: Set Vertex -> Graph -> Graph -> (Int, Int)
distanceOnParam param g1 g2 = (sd, wd)
  where
    restrict g = Graph (Set.intersection (vertices g) param) (Set.filter inParam (edges g))
    inParam (u,v) = Set.member u param && Set.member v param
    g1r = restrict g1
    g2r = restrict g2
    sd = strongDistance g1r g2r
    wd = weakDistance g1r g2r
