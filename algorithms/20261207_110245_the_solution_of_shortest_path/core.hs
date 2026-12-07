module Core where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (fromMaybe)

type Vertex = Int
type Weight = Int
type Graph  = Map.Map Vertex [(Vertex, Weight)]

-- Dijkstra returning distance map
dijkstra :: Graph -> Vertex -> Map.Map Vertex Weight
dijkstra g src = go (Map.singleton src 0) (Set.singleton (0, src))
  where
    go dist q
      | Set.null q = dist
      | otherwise  =
          let ((d,u), q') = Set.deleteFindMin q
          in if d > Map.findWithDefault maxBound u dist
                then go dist q'                     -- stale entry
                else let (dist', q'') = relax u d dist q' (neighbors u)
                     in go dist' q''
    neighbors v = fromMaybe [] (Map.lookup v g)
    relax u du dist q [] = (dist, q)
    relax u du dist q ((v,w):es) =
      let dv = du + w
          old = Map.findWithDefault maxBound v dist
      in if dv < old
            then relax u du (Map.insert v dv dist) (Set.insert (dv,v) q) es
            else relax u du dist q es

-- Dijkstra with predecessor map for path reconstruction
dijkstraWithPred :: Graph -> Vertex -> (Map.Map Vertex Weight, Map.Map Vertex Vertex)
dijkstraWithPred g src = go (Map.singleton src 0) Map.empty (Set.singleton (0, src))
  where
    go dist pred q
      | Set.null q = (dist, pred)
      | otherwise  =
          let ((d,u), q') = Set.deleteFindMin q
          in if d > Map.findWithDefault maxBound u dist
                then go dist pred q'
                else let (dist', pred', q'') = relax u d dist pred q' (neighbors u)
                     in go dist' pred' q''
    neighbors v = fromMaybe [] (Map.lookup v g)
    relax u du dist pred q [] = (dist, pred, q)
    relax u du dist pred q ((v,w):es) =
      let dv = du + w
          old = Map.findWithDefault maxBound v dist
      in if dv < old
            then relax u du (Map.insert v dv dist) (Map.insert v u pred) (Set.insert (dv,v) q) es
            else relax u du dist pred q es

shortestPathLength :: Graph -> Vertex -> Vertex -> Maybe Weight
shortestPathLength g s t = Map.lookup t (dijkstra g s)

shortestPath :: Graph -> Vertex -> Vertex -> Maybe (Weight, [Vertex])
shortestPath g s t = 
  let (dist, pred) = dijkstraWithPred g s
  in case Map.lookup t dist of
       Nothing -> Nothing
       Just d  -> Just (d, reverse (build t))
  where
    build v = case Map.lookup v pred of
                Nothing -> [v]
                Just p  -> v : build p

-- ---------- Critical Path (longest path) for DAG ----------
-- Kahn's topological sort; returns Nothing on cycles
topologicalOrder :: Graph -> Maybe [Vertex]
topologicalOrder g = go indeg [] zeroSet
  where
    indeg0 = Map.fromList [(v,0) | v <- Map.keys g]
    indeg  = foldl (\m (u, outs) -> foldl (\m' (v,_) -> Map.insertWith (+) v 1 m') m outs) indeg0 (Map.toList g)
    zeroSet = Set.fromList [v | (v,0) <- Map.toList indeg]
    go indeg' order zs
      | Set.null zs = if Map.null indeg' then Just (reverse order) else Nothing
      | otherwise   =
          let v = Set.findMin zs
              zs' = Set.delete v zs
              (indeg'', zs'') = foldl update (indeg', zs') (fromMaybe [] (Map.lookup v g))
          in go indeg'' (v:order) zs''
    update (m, zs) (w,_) =
      let d = m Map.! w - 1
          m' = if d == 0 then Map.delete w m else Map.insert w d m
          zs' = if d == 0 then Set.insert w zs else zs
      in (m', zs')

-- reverse adjacency list
reverseGraph :: Graph -> Graph
reverseGraph g = Map.fromListWith (++) 
  [ (v, [(u,w)]) | (u, outs) <- Map.toList g, (v,w) <- outs ]

criticalPath :: Graph -> Maybe (Weight, [Vertex])
criticalPath g = do
  order <- topologicalOrder g
  let rev = reverseGraph g
      -- earliest start times
      es = foldl (\m u ->
            let preds = Map.findWithDefault [] u rev
                best  = maximum (0 : [m Map.! p + w | (p,w) <- preds])
            in Map.insert u best m) Map.empty order
      projDur = maximum (Map.elems es)
      -- latest start times
      ls = foldr (\u m ->
            let succs = Map.findWithDefault [] u g
                best  = minimum (projDur : [m Map.! v - w | (v,w) <- succs])
            in Map.insert u best m) (Map.fromList [(v,projDur) | v <- order]) order
      crit = [v | v <- order, es Map.! v == ls Map.! v]
  return (projDur, crit)
