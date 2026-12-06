module Types where

-- | Simple undirected graph representation.
--   Nodes are numbered from 0 to (numNodes - 1).
data Graph = Graph
  { numNodes :: Int               -- ^ Number of vertices
  , edges    :: [(Int, Int)]      -- ^ List of undirected edges (u,v) with u < v
  } deriving (Show, Eq)

type Signal = [Double]             -- ^ Signal defined on graph vertices
