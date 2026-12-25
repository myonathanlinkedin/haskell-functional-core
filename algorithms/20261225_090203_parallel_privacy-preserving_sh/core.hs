module Core where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.List (foldl', minimumBy)
import Data.Ord (comparing)

type Node = Int
type Edge = (Node, Node, Double)
type Graph = [Edge]

-- | Add noise to each edge weight. The noise list is cycled if shorter than edges.
addNoise :: [Double] -> Graph -> Graph
addNoise noises edges = zipWith add edges (cycle noises)
  where
    add (u, v, w) n = (u, v, w + n)

-- | Build adjacency map for undirected graph.
buildAdj :: Graph -> Map Node [(Node, Double)]
buildAdj edges = foldl' insertEdge Map.empty edges
  where
    insertEdge m (u, v, w) =
      let m1 = Map.insertWith (++) u [(v, w)] m
      in Map.insertWith (++) v [(u, w)] m1

-- | Dijkstra's algorithm for non‑negative edge weights.
-- Returns list of (node, distance) for all nodes reachable from source.
dijkstra :: Graph -> Node -> [(Node, Double)]
dijkstra edges src = Map.toList finalDist
  where
    adj = buildAdj edges
    nodes = Map.keys adj
    inf  = 1/0 :: Double
    initDist = Map.fromList $ map (\n -> if n == src then (n, 0) else (n, inf)) nodes
    finalDist = dijkstra' initDist nodes
    dijkstra' dist [] = dist
    dijkstra' dist unvisited =
      let u = minimumBy (comparing (\n -> Map.findWithDefault inf n dist)) unvisited
          du = Map.findWithDefault inf u dist
      in if du == inf
         then dist
         else
           let neighbors = Map.findWithDefault [] u adj
               relax dists (v, w) =
                 let dv = Map.findWithDefault inf v dists
                     newDist = du + w
                 in if newDist < dv
                    then Map.insert v newDist dists
                    else dists
               dist' = foldl' relax dist neighbors
               unvisited' = filter (/= u) unvisited
           in dijkstra' dist' unvisited'
