module Core (
    Task(..),
    Worker(..),
    Schedule,
    scheduleTasks,
    assignTask,
    updateWorkerLoad,
    canAssign
) where

-- | Unique identifier for a task.
type TaskId = Int

-- | Unique identifier for a worker.
type WorkerId = Int

-- | A training task with a required amount of compute units.
data Task = Task
    { taskId      :: TaskId   -- ^ Identifier
    , computeReq  :: Int      -- ^ Required compute (must be > 0)
    } deriving (Eq, Show)

-- | A worker node with a total capacity and its current load.
data Worker = Worker
    { workerId    :: WorkerId -- ^ Identifier
    , capacity    :: Int      -- ^ Maximum compute the worker can handle (must be > 0)
    , currentLoad :: Int      -- ^ Compute already assigned (>= 0, <= capacity)
    } deriving (Eq, Show)

-- | Resulting schedule: each task paired with the worker that will execute it.
type Schedule = [(Task, WorkerId)]

-- | Determine whether a task can be assigned to a given worker.
canAssign :: Task -> Worker -> Bool
canAssign task w = computeReq task + currentLoad w <= capacity w

-- | Return a new worker with its load increased by the task's requirement.
updateWorkerLoad :: Task -> Worker -> Worker
updateWorkerLoad task w = w { currentLoad = currentLoad w + computeReq task }

-- | Pure decision model: pick the worker that will have the smallest load after assignment.
--   Returns Nothing if no worker can accommodate the task.
assignTask :: Task -> [Worker] -> Maybe (Worker, [Worker])
assignTask task ws =
    let feasible = filter (canAssign task) ws
    in case feasible of
        [] -> Nothing
        _  -> let best = minimumByLoad feasible
                  updated = map (\w -> if workerId w == workerId best then updateWorkerLoad task w else w) ws
              in Just (best, updated)
  where
    -- Choose worker with minimal resulting load (currentLoad + computeReq)
    minimumByLoad :: [Worker] -> Worker
    minimumByLoad = foldr1 (\w1 w2 ->
        let load1 = currentLoad w1 + computeReq task
            load2 = currentLoad w2 + computeReq task
        in if load1 <= load2 then w1 else w2)

-- | Schedule a list of tasks onto a list of workers using the decision model.
--   Returns either an error message or the complete schedule.
scheduleTasks :: [Task] -> [Worker] -> Either String Schedule
scheduleTasks [] _ = Right []
scheduleTasks (t:ts) workers = case assignTask t workers of
    Nothing -> Left $ "Task " ++ show (taskId t) ++ " cannot be assigned (insufficient capacity)."
    Just (chosen, workers') ->
        case scheduleTasks ts workers' of
            Left err -> Left err
            Right rest -> Right $ (t, workerId chosen) : rest

-- Helper: strict equality for Int to avoid warnings about unused imports
{-# INLINE canAssign #-}
{-# INLINE updateWorkerLoad #-}
{-# INLINE assignTask #-}
{-# INLINE scheduleTasks #-}
