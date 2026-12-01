module Core where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)
import Data.List (foldl')

type Node  = Int
type Color = Int
type Edge  = (Node, Node, Color)

-- | Compute a clustering of a graph with colored edges.
--   Nodes incident to edges of more than one color are deleted (soft penalty).
--   Remaining nodes are partitioned into connected components using only edges
--   whose color matches the unique incident color of their endpoints.
--   Returns a pair (clusters, deletedNodes).
clusterGraph :: Int -> [Edge] -> ([[Node]], [Node])
clusterGraph n edges = (clusters, Set.toList deleted)
  where
    -- Map each node to the set of colors of its incident edges
    nodeColors :: Map.Map Node (Set.Set Color)
    nodeColors = foldl' insertEdge Map.empty edges
      where
        insertEdge m (u,v,c) =
          let upd = Set.insert c
          in Map.insertWith Set.union u (Set.singleton c) $
             Map.insertWith Set.union v (Set.singleton c) m

    -- Nodes that have >1 incident colors are deleted
    deleted :: Set.Set Node
    deleted = Map.foldrWithKey collect Set.empty nodeColors
      where
        collect node cols acc
          | Set.size cols > 1 = Set.insert node acc
          | otherwise         = acc

    -- Nodes that are kept (including isolated nodes)
    kept :: Set.Set Node
    kept = Set.difference (Set.fromList [1..n]) deleted

    -- For kept nodes, determine their unique incident color (if any)
    nodeColorMap :: Map.Map Node Color
    nodeColorMap = Map.foldrWithKey assign Map.empty nodeColors
      where
        assign node cols acc
          | Set.size cols == 1 && Set.member node kept =
              Map.insert node (Set.findMin cols) acc
          | otherwise = acc  -- isolated nodes or deleted nodes

    -- Build adjacency map for kept nodes using only edges that respect colors
    adjMap :: Map.Map Node (Set.Set Node)
    adjMap = foldl' addEdge Map.empty edges
      where
        addEdge m (u,v,c)
          | Set.member u kept && Set.member v kept &&
            Map.lookup u nodeColorMap == Just c &&
            Map.lookup v nodeColorMap == Just c =
                let m1 = Map.insertWith Set.union u (Set.singleton v) m
                in Map.insertWith Set.union v (Set.singleton u) m1
          | otherwise = m

    -- Depth‑first search to collect a component
    dfs :: Node -> Set.Set Node -> (Set.Set Node, Set.Set Node)
    dfs start visited = go (Set.singleton start) visited
      where
        go frontier vis
          | Set.null frontier = (vis, Set.empty)
          | otherwise =
              let node = Set.findMin frontier
                  frontier' = Set.delete node frontier
                  vis' = Set.insert node vis
                  neighbours = fromMaybe Set.empty (Map.lookup node adjMap)
                  new = Set.difference neighbours vis'
                  frontier'' = Set.union frontier' new
              in go frontier'' vis'

    -- Extract all components
    components :: [Set.Set Node]
    components = goAll kept []
      where
        goAll remaining comps
          | Set.null remaining = comps
          | otherwise =
              let start = Set.findMin remaining
                  (comp, _) = dfs start Set.empty
                  remaining' = Set.difference remaining comp
              in goAll remaining' (comp:comps)

    -- Convert components to list of nodes, add isolated kept nodes without edges
    clusters :: [[Node]]
    clusters = map Set.toList components
