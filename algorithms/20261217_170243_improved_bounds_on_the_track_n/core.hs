module Core (
    Vertex,
    Graph,
    TrackAssignment,
    mkGraph,
    bfsLayers,
    assignTracks,
    verifyLayout,
    trackLayout
) where

import qualified Data.IntMap.Strict as IM
import qualified Data.IntSet as IS
import Data.List (sortOn, nub)
import Data.Maybe (fromMaybe)

type Vertex = Int
type Graph = IM.IntMap [Vertex]          -- adjacency list, undirected

-- | Build a graph from a list of undirected edges.
mkGraph :: [(Vertex, Vertex)] -> Graph
mkGraph es = IM.fromListWith (++) $ concatMap (\(a,b) -> [(a,[b]),(b,[a])]) es

-- | Breadth‑first search layering.
-- Returns a map from vertex to its distance (layer) from the start vertex.
bfsLayers :: Graph -> Vertex -> IM.IntMap Int
bfsLayers g start = bfs IM.empty (IS.singleton start) 0
  where
    bfs :: IM.IntMap Int -> IS.IntSet -> Int -> IM.IntMap Int
    bfs layers frontier d
        | IS.null frontier = layers
        | otherwise =
            let newLayers = IS.foldr (\v acc -> IM.insert v d acc) layers frontier
                next = IS.foldr (\v acc ->
                        let neigh = fromMaybe [] (IM.lookup v g)
                        in foldr (\n s -> if IM.member n newLayers then s else IS.insert n s) acc neigh
                      ) IS.empty frontier
            in bfs newLayers next (d+1)

-- | Track assignment derived from layers.
-- The first component maps each vertex to its track number (0..k-1).
-- The second component maps each track to the ordered list of vertices on that track.
type TrackAssignment = (IM.IntMap Int, IM.IntMap [Vertex])

assignTracks :: Int -> IM.IntMap Int -> TrackAssignment
assignTracks k layers = (vTrack, tOrder)
  where
    vTrack = IM.map (`mod` k) layers
    -- order vertices first by layer, then by vertex id for determinism
    ordered = sortOn (\v -> (layers IM.! v, v)) (IM.keys layers)
    grouped = foldr (\v acc ->
                let tr = vTrack IM.! v
                in IM.insertWith (++) tr [v] acc
              ) IM.empty ordered
    tOrder = grouped

-- | Verify that a given track assignment is a valid track layout:
--   (1) each edge connects vertices on distinct tracks,
--   (2) no two edges on the same pair of tracks cross.
verifyLayout :: Graph -> TrackAssignment -> Bool
verifyLayout g (vTrack, tOrder) = all edgeCondition edges && all pairwiseNoCross edgePairs
  where
    edges :: [(Vertex, Vertex)]
    edges = [(u,v) | (u,vs) <- IM.toList g, v <- vs, u < v]

    edgeCondition (u,v) = vTrack IM.! u /= vTrack IM.! v

    -- position of a vertex inside its track (0‑based)
    posMap :: IM.IntMap Int
    posMap = IM.fromList
        [ (v, idx)
        | (_, vs) <- IM.toList tOrder
        , (idx, v) <- zip [0..] vs
        ]

    edgePairs :: [((Vertex, Vertex), (Vertex, Vertex))]
    edgePairs = [ (e1, e2) | (e1:rest) <- tails edges, e2 <- rest ]

    tails :: [a] -> [[a]]
    tails [] = []
    tails xs@(_:xs') = xs : tails xs'

    pairwiseNoCross ((u,v),(x,y)) =
        let tu = vTrack IM.! u
            tv = vTrack IM.! v
            tx = vTrack IM.! x
            ty = vTrack IM.! y
            pu = posMap IM.! u
            pv = posMap IM.! v
            px = posMap IM.! x
            py = posMap IM.! y
            samePair = (tu == tx && tv == ty) || (tu == ty && tv == tx)
        in not samePair || not (edgesCross tu tv pu pv px py)

    -- edges (a,b) on tracks (t1,t2) cross iff the ordering on each track is opposite.
    edgesCross :: Int -> Int -> Int -> Int -> Int -> Int -> Bool
    edgesCross t1 t2 p1 p2 q1 q2
        | t1 == t2 = False   -- should never happen (different tracks enforced)
        | otherwise =
            let (a1,a2,b1,b2) = if t1 < t2 then (p1,p2,q1,q2) else (q1,q2,p1,p2)
            in (a1 < b1 && a2 > b2) || (a1 > b1 && a2 < b2)

-- | Attempt to produce a track layout using at most @k@ tracks.
-- Returns 'Nothing' if the produced layout violates the track constraints.
trackLayout :: Int -> Graph -> Maybe TrackAssignment
trackLayout k g
    | IM.null g = Just (IM.empty, IM.empty)
    | otherwise =
        let start = fst (IM.findMin g)
            layers = bfsLayers g start
            assign = assignTracks k layers
        in if verifyLayout g assign then Just assign else Nothing
