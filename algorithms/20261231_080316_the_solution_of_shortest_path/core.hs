module Core
  ( Edge(..), Node, Weight,
    buildAdj,
    dijkstra,
    topologicalOrder,
    criticalPath
  ) where

import Data.Map (Map)
import qualified Data.Map as M
import Data.Set (Set)
import qualified Data.Set as S
import Data.List (sort, sortOn, nub)

type Node = Int
type Weight = Int

data Edge = Edge { src :: Node, dst :: Node, w :: Weight }
  deriving (Eq, Show)

-- Build adjacency list: node -> [(neighbor, weight)]
buildAdj :: [Edge] -> Map Node [(Node, Weight)]
buildAdj es = M.fromListWith (++) [(s, [(t, wt)]) | Edge s t wt <- es]

-- Dijkstra's algorithm for shortest paths from a source node.
-- Returns (distances, predecessors) where distances maps node -> min distance.
-- Time: O((V + E) log V) with a simple list-based priority queue (O(V^2) worst case).
-- Space: O(V + E)
dijkstra :: Node -> [Edge] -> (Map Node Weight, Map Node Node)
dijkstra src edges =
  let adj = buildAdj edges
      allNodes = M.keysSet adj `S.union` S.fromList [src]
      -- Simple Dijkstra using a list as priority queue
      go dists preds visited pq
        | S.null pq = (dists, preds)
        | otherwise =
            let (u, du) = head pq
                pq' = tail pq
                in
                  if S.member u visited
                    then go dists preds visited pq'
                    else
                      let visited' = S.insert u visited
                          relax (v, w) =
                            let nd = du + w
                                in
                                  if M.notMember v dists || nd < M.findWithDefault maxBound v dists
                                    then (M.insert v nd dists, M.insert v u preds)
                                    else (dists, preds)
                          (dists', preds') = foldl (\(d, p) e -> relax e) (dists, preds) (M.findWithDefault [] u adj)
                          in go dists' preds' visited' pq'
      in go (M.singleton src 0) M.empty S.empty [(src, 0)]

-- Topological sort using Kahn's algorithm.
-- Returns Nothing if graph has a cycle, Just [nodes] otherwise.
-- Time: O(V + E), Space: O(V + E)
topologicalOrder :: [Edge] -> Maybe [Node]
topologicalOrder edges =
  let adj = buildAdj edges
      allNodes = M.keysSet adj
      inNodes = M.fromListWith (+) [(t, 1) | Edge _ t _ <- edges]
      -- Initialize queue with nodes having in-degree 0
      initialQueue = [n | n <- M.keys inNodes, M.findWithDefault 0 n inNodes == 0]
                   ++ [n | n <- M.keys adj, M.notMember n inNodes]
      go queue inDeg result
        | null queue =
            if length result == S.size allNodes
              then Just result
              else Nothing
        | otherwise =
            let u = head queue
                queue' = tail queue
                result' = u : result
                neighbors = M.findWithDefault [] u adj
                updateInDeg (v, _) =
                  let d = M.findWithDefault 0 v inDeg
                      in
                        if d == 1
                          then (M.insert v 0 inDeg, v : queue')
                          else (M.insert v (d - 1) inDeg, queue')
                (inDeg', queue'') = foldl (\(idg, q) e -> updateInDeg e) (inDeg, queue') neighbors
                in go queue'' inDeg' result'
      in go (nub initialQueue) inNodes []

-- Critical path in a DAG: longest path from any source to any sink.
-- Uses topological order and dynamic programming.
-- Returns (criticalPathLength, path) where path is the list of nodes.
-- Time: O(V + E), Space: O(V + E)
criticalPath :: [Edge] -> Maybe (Weight, [Node])
criticalPath edges =
  case topologicalOrder edges of
    Nothing -> Nothing
    Just topo ->
      let adj = buildAdj edges
          allNodes = S.fromList topo
          -- dist[v] = longest path ending at v
          -- pred[v] = predecessor on the longest path to v
          go dists preds
            | null topo =
                let maxNode = case M.toList dists of
                                [] -> Nothing
                                _  -> Just (maximumBy (\(a, _) (b, _) -> compare a b) (M.toList dists))
                    in case maxNode of
                         Nothing -> Nothing
                         Just (maxDist, endNode) ->
                           let path = reverse (reconstruct preds endNode)
                           in Just (maxDist, path)
            | otherwise =
                let u = head topo
                    topo' = tail topo
                    du = M.findWithDefault 0 u dists
                    relax (v, w) =
                      let nd = du + w
                          in
                            if M.notMember v dists || nd > M.findWithDefault 0 v dists
                              then (M.insert v nd dists, M.insert v u preds)
                              else (dists, preds)
                    (dists', preds') = foldl (\(d, p) e -> relax e) (dists, preds) (M.findWithDefault [] u adj)
                    in go dists' preds'
          in go M.empty M.empty

reconstruct :: Map Node Node -> Node -> [Node]
reconstruct preds node =
  let p = M.lookup node preds
      in case p of
           Nothing -> [node]
           Just prev -> node : reconstruct preds prev
