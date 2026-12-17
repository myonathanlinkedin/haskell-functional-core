module Core (
    Object(..),
    Allocation(..),
    allocatePareto,
    bestAllocation
) where

import qualified Data.IntMap.Strict as IM
import Data.List (foldl')
import Data.Maybe (catMaybes)

-- | Representation of an object that may be placed in SPM.
data Object = Object
    { objId        :: Int   -- ^ Unique identifier
    , objSize      :: Int   -- ^ Size in bytes
    , objFreq      :: Int   -- ^ Access frequency (per unit time)
    , objAccessCost:: Int   -- ^ Cost per access when resident in SPM
    , objDmaCost   :: Int   -- ^ Cost per access when fetched via DMA
    } deriving (Show, Eq)

-- | Allocation result: total runtime cost, total DMA transfer count, and list of allocated object ids.
data Allocation = Allocation
    { allocCost   :: Int    -- ^ Sum of (frequency * per-access cost) over all objects
    , allocDmaCnt :: Int    -- ^ Number of objects that are not resident (require DMA)
    , allocIds    :: [Int]  -- ^ IDs of objects placed in SPM
    } deriving (Show, Eq)

-- | Combine two allocations, keeping the Pareto-optimal ones.
prunePareto :: [Allocation] -> [Allocation]
prunePareto = foldr insert []
  where
    insert a [] = [a]
    insert a acc
        | any (dominates a) acc = acc
        | otherwise = a : filter (not . dominates a) acc

    dominates a b = allocCost a <= allocCost b
                 && allocDmaCnt a <= allocDmaCnt b
                 && (allocCost a < allocCost b || allocDmaCnt a < allocDmaCnt b)

-- | Core DP that builds Pareto-optimal allocations for a given SPM capacity.
allocatePareto :: Int          -- ^ Total SPM capacity (bytes)
               -> [Object]     -- ^ List of objects to consider
               -> [Allocation] -- ^ Pareto-optimal allocations
allocatePareto capacity objs = finalPareto
  where
    -- Map from used size to list of Pareto allocations achieving that size.
    initMap :: IM.IntMap [Allocation]
    initMap = IM.singleton 0 [Allocation 0 0 []]

    step :: IM.IntMap [Allocation] -> Object -> IM.IntMap [Allocation]
    step mp obj = IM.foldlWithKey' update IM.empty mp
      where
        update acc usedSize allocs = foldl' (processAlloc usedSize) acc allocs

        processAlloc :: Int -> IM.IntMap [Allocation] -> Allocation -> IM.IntMap [Allocation]
        processAlloc usedSize acc alloc =
            let -- Option 1: keep object out of SPM (DMA)
                costDma = allocCost alloc + objFreq obj * objDmaCost obj
                dmaCntDma = allocDmaCnt alloc + 1
                allocDma = Allocation costDma dmaCntDma (allocIds alloc)

                -- Insert under same usedSize
                acc1 = IM.insertWith (++) usedSize [allocDma] acc

                -- Option 2: place object in SPM if space permits
                newSize = usedSize + objSize obj
                acc2 = if newSize <= capacity
                       then let costSpm = allocCost alloc + objFreq obj * objAccessCost obj
                                allocSpm = Allocation costSpm (allocDmaCnt alloc) (objId obj : allocIds alloc)
                            in IM.insertWith (++) newSize [allocSpm] acc1
                       else acc1
            in acc2

    finalMap :: IM.IntMap [Allocation]
    finalMap = foldl' step initMap objs

    -- Gather all allocations and prune globally
    allAllocs :: [Allocation]
    allAllocs = concat $ IM.elems finalMap

    finalPareto :: [Allocation]
    finalPareto = prunePareto allAllocs

-- | Choose the best allocation according to the primary objective (cost) and secondary (DMA count).
bestAllocation :: Int -> [Object] -> Allocation
bestAllocation capacity objs = case allocatePareto capacity objs of
    [] -> Allocation 0 0 []  -- No objects, trivial allocation
    xs -> foldl1 better xs
  where
    better a b
        | allocCost a < allocCost b = a
        | allocCost a > allocCost b = b
        | allocDmaCnt a <= allocDmaCnt b = a
        | otherwise = b
