module Core where

import Data.List (foldl')
import Data.Maybe (mapMaybe)
import Control.Monad (foldM)

-- | Operations supported by the simple register.
data Op = Write Int | Read
  deriving (Eq, Show)

-- | Results returned by operations.
data Result = WriteResult | ReadResult Int
  deriving (Eq, Show)

type OpId = Int

-- | Events in a concurrent history.
data Event
  = Inv OpId Op          -- ^ Invocation of an operation.
  | Resp OpId Result     -- ^ Response of an operation.
  deriving (Eq, Show)

type History = [Event]

-- | A completed operation with its temporal bounds.
data Operation = Operation
  { opId   :: OpId
  , op     :: Op
  , start  :: Int      -- ^ Index of the invocation event in the history.
  , end    :: Int      -- ^ Index of the response event in the history.
  , result :: Result
  } deriving (Eq, Show)

-- Pair invocations with responses, producing a list of completed operations.
pairOperations :: History -> Either String [Operation]
pairOperations hist = go hist 0 [] [] where
  go [] _ _ acc = Right (reverse acc)
  go (e:es) idx pending acc = case e of
    Inv i o   -> go es (idx+1) ((i,o,idx):pending) acc
    Resp i r  -> case lookup i pending of
      Nothing -> Left $ "Response without matching invocation for id " ++ show i
      Just (op',st) ->
        let opRec = Operation i op' st idx r
            pending' = filter (\(pid,_,_) -> pid /= i) pending
        in go es (idx+1) pending' (opRec:acc)

-- Real‑time precedence: A must precede B if A finishes before B starts.
realTimePrecedes :: Operation -> Operation -> Bool
realTimePrecedes a b = end a < start b

-- Compute all topological sorts (linearizations) respecting real‑time order.
allLinearizations :: [Operation] -> [[Operation]]
allLinearizations ops = topsort ops where
  topsort [] = [[]]
  topsort xs =
    [ o:rest
    | o <- available xs
    , let xs' = filter (\op -> opId op /= opId o) xs
    , rest <- topsort xs'
    ]

  -- Operations with no remaining predecessors.
  available ys = [ o | o <- ys, null (predecessors o ys) ]

  predecessors o ys = [ p | p <- ys, realTimePrecedes p o ]

-- | Specification type class.
class Spec s where
  type State s
  initialState :: State s
  -- ^ Apply an operation with its observed result; Nothing = violation.
  applyOp :: State s -> Op -> Result -> Maybe (State s)

-- Simple atomic register specification.
data Register = Register

instance Spec Register where
  type State Register = Int
  initialState = 0
  applyOp _ (Write v) WriteResult = Just v
  applyOp st Read (ReadResult r)
    | r == st   = Just st
    | otherwise = Nothing
  applyOp _ _ _ = Nothing

-- Simulate a sequential execution of operations; returns True iff all steps fit the spec.
checkSequential :: Spec s => [Operation] -> Bool
checkSequential ops = case foldM step initialState ops of
    Just _  -> True
    Nothing -> False
  where
    step st o = applyOp st (op o) (result o)

-- | Determine linearizability of a history w.r.t. a given specification.
linearizable :: Spec s => History -> Either String Bool
linearizable hist = do
  ops <- pairOperations hist
  let candidates = allLinearizations ops
  return $ any checkSequential candidates
