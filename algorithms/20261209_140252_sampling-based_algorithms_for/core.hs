module Core where

import System.Random (StdGen, randomR)
import Data.List (minimumBy, sortOn)
import Data.Maybe (catMaybes, fromMaybe)

-- | 2‑D point
type Point = (Double, Double)

-- | Axis aligned rectangle obstacle
data Rectangle = Rect
  { xMin :: Double
  , xMax :: Double
  , yMin :: Double
  , yMax :: Double
  } deriving (Show, Eq)

-- | Configuration space definition
data ConfigSpace = ConfigSpace
  { xLow      :: Double
  , xHigh     :: Double
  , yLow      :: Double
  , yHigh     :: Double
  , obstacles :: [Rectangle]
  } deriving (Show, Eq)

-- | Tree node used by RRT*
data Node = Node
  { nodeId :: Int
  , point  :: Point
  , parent :: Maybe Int   -- ^ Nothing for the root
  , cost   :: Double      -- ^ Cost from root to this node
  } deriving (Show, Eq)

type Tree = [Node]

-- | Euclidean distance
distance :: Point -> Point -> Double
distance (x1,y1) (x2,y2) = sqrt ((x1-x2)*(x1-x2) + (y1-y2)*(y1-y2))

-- | Sample a random point inside the bounds of the configuration space.
samplePoint :: ConfigSpace -> StdGen -> (Point, StdGen)
samplePoint cs gen0 =
  let (x, gen1) = randomR (xLow cs, xHigh cs) gen0
      (y, gen2) = randomR (yLow cs, yHigh cs) gen1
  in ((x,y), gen2)

-- | Check whether a point lies inside a rectangle.
insideRect :: Point -> Rectangle -> Bool
insideRect (x,y) r = x >= xMin r && x <= xMax r && y >= yMin r && y <= yMax r

-- | Collision test for a single point.
collisionPoint :: ConfigSpace -> Point -> Bool
collisionPoint cs p = any (insideRect p) (obstacles cs)

-- | Discretised collision test for a line segment.
collisionFree :: ConfigSpace -> Point -> Point -> Bool
collisionFree cs p1 p2 = not $ any (collisionPoint cs) (segmentPoints p1 p2 0.05)

-- | Generate points along a segment with step size `delta`.
segmentPoints :: Point -> Point -> Double -> [Point]
segmentPoints (x1,y1) (x2,y2) delta =
  let d = distance (x1,y1) (x2,y2)
      steps = max 1 (ceiling (d / delta))
      interp i = let t = fromIntegral i / fromIntegral steps
                 in (x1 + t*(x2-x1), y1 + t*(y2-y1))
  in map interp [0..steps]

-- | Return the node in the tree closest to a given point.
nearest :: Tree -> Point -> Node
nearest tr q = minimumBy (\a b -> compare (distance (point a) q) (distance (point b) q)) tr

-- | Return all nodes within radius `r` of point `q`.
near :: Tree -> Point -> Double -> [Node]
near tr q r = filter (\n -> distance (point n) q <= r) tr

-- | Steer from `from` towards `to` with maximum step length `eta`.
steer :: ConfigSpace -> Point -> Point -> Double -> Point
steer cs from to eta
  | d <= eta = to
  | otherwise = let t = eta / d
                in (x1 + t*(x2-x1), y1 + t*(y2-y1))
  where
    d = distance from to
    (x1,y1) = from
    (x2,y2) = to

-- | Insert a node into the tree, assigning a fresh identifier.
insertNode :: Tree -> Point -> Maybe Int -> Double -> Node
insertNode tr p mp c = Node { nodeId = newId, point = p, parent = mp, cost = c }
  where newId = if null tr then 0 else 1 + maximum (map nodeId tr)

-- | Rewire the tree locally around a new node.
rewire :: ConfigSpace -> Double -> Tree -> Node -> [Node] -> Tree
rewire cs eta tr newNode candidates = foldl tryRewire tr candidates
  where
    tryRewire acc n
      | collisionFree cs (point newNode) (point n) &&
        cost newNode + distance (point newNode) (point n) < cost n =
          let n' = n { parent = Just (nodeId newNode)
                    , cost   = cost newNode + distance (point newNode) (point n) }
          in replaceNode acc n'
      | otherwise = acc

    replaceNode xs n' = n' : filter ((/= nodeId n') . nodeId) xs

-- | Perform a single RRT* iteration.
rrtStarStep :: ConfigSpace -> Double -> Double -> StdGen -> Tree -> (Tree, StdGen)
rrtStarStep cs eta radius gen tree0 =
  let (qRand, gen1) = samplePoint cs gen
      qNearNode = nearest tree0 qRand
      qNew = steer cs (point qNearNode) qRand eta
  in if not (collisionFree cs (point qNearNode) qNew)
        then (tree0, gen1)  -- discard sample
        else
          let nearNodes = near tree0 qNew radius
              (bestParent, bestCost) = selectParent cs qNew nearNodes (cost qNearNode + distance (point qNearNode) qNew)
              newNode = insertNode tree0 qNew (Just (nodeId bestParent)) bestCost
              tree1 = newNode : tree0
              tree2 = rewire cs radius tree1 newNode nearNodes
          in (tree2, gen1)

-- | Choose the best parent among near nodes.
selectParent :: ConfigSpace -> Point -> [Node] -> Double -> (Node, Double)
selectParent cs qNew candidates defaultCost =
  foldl better (Node (-1) (0,0) Nothing defaultCost, defaultCost) candidates
  where
    better (bestNode,bestC) n
      | collisionFree cs (point n) qNew &&
        cost n + distance (point n) qNew < bestC = (n, cost n + distance (point n) qNew)
      | otherwise = (bestNode,bestC)

-- | Run RRT* for a fixed number of iterations.
rrtStar :: ConfigSpace -> Point -> Point -> Double -> Double -> Int -> StdGen -> Tree
rrtStar cs qStart qGoal eta radius maxIter gen0 =
  let root = insertNode [] qStart Nothing 0.0
      loop 0 tr _ = tr
      loop n tr g =
        let (tr', g') = rrtStarStep cs eta radius g tr
        in loop (n-1) tr' g'
  in loop maxIter [root] gen0
