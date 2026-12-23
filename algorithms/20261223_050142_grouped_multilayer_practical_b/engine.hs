module Engine where

import Types
import Data.List (find)

--------------------------------------------------------------------
-- Configuration constants (the algorithm is parametrised by f)
--------------------------------------------------------------------
f :: Int
f = 1                     -- tolerate up to 1 Byzantine node (requires 3f+1 = 4 nodes)

--------------------------------------------------------------------
-- Helper: deterministic digest for a request (pure, no crypto)
--------------------------------------------------------------------
digest :: Request -> Digest
digest (Request c op) = show (c, op)   -- simple, collision‑free for demo purposes

--------------------------------------------------------------------
-- Primary election (round‑robin over the fixed node set)
--------------------------------------------------------------------
isPrimary :: ViewNumber -> NodeId -> Bool
isPrimary v nid = nid == (v `mod` 4)   -- assumes exactly 4 nodes (3f+1)

--------------------------------------------------------------------
-- Initialise a node's state
--------------------------------------------------------------------
initialState :: NodeId -> NodeState
initialState nid = NodeState nid 0 []

--------------------------------------------------------------------
-- Log lookup utilities (pure)
--------------------------------------------------------------------
lookupLog :: SequenceNumber -> NodeState -> Maybe LogEntry
lookupLog s st = find (\(seq',_,_,_,_) -> seq' == s) (nsLog st)

hasSeq :: SequenceNumber -> NodeState -> Bool
hasSeq s st = case lookupLog s st of
                Just _  -> True
                Nothing -> False

preparesFor :: SequenceNumber -> NodeState -> [NodeId]
preparesFor s st = maybe [] (\(_,_,_,ps,_) -> ps) (lookupLog s st)

commitsFor :: SequenceNumber -> NodeState -> [NodeId]
commitsFor s st = maybe [] (\(_,_,_,_,cs) -> cs) (lookupLog s st)

--------------------------------------------------------------------
-- Core state transition: process a single incoming message
--------------------------------------------------------------------
processMessage :: NodeState -> Message -> NodeState
processMessage st msg = case msg of
  PrePrepare v s d r p ->
    if v == nsView st && isPrimary v p && not (hasSeq s st)
       then st { nsLog = (s,d,r,[],[]) : nsLog st }
       else st

  Prepare v s d n ->
    if v == nsView st && hasSeq s st && not (elem n (preparesFor s st))
       then addPrepare st s n
       else st

  Commit v s d n ->
    if v == nsView st && hasSeq s st && not (elem n (commitsFor s st))
       then addCommit st s n
       else st

--------------------------------------------------------------------
-- Log mutation helpers (pure)
--------------------------------------------------------------------
addPrepare :: NodeState -> SequenceNumber -> NodeId -> NodeState
addPrepare st s n = st { nsLog = map upd (nsLog st) }
  where
    upd entry@(seq',d,r,ps,cs)
      | seq' == s = (seq',d,r, n:ps, cs)
      | otherwise = entry

addCommit :: NodeState -> SequenceNumber -> NodeId -> NodeState
addCommit st s n = st { nsLog = map upd (nsLog st) }
  where
    upd entry@(seq',d,r,ps,cs)
      | seq' == s = (seq',d,r, ps, n:cs)
      | otherwise = entry

--------------------------------------------------------------------
-- Decision predicate: a request is committed when ≥ 2f+1 prepares
-- and ≥ 2f+1 commits have been collected for the same sequence number.
--------------------------------------------------------------------
decidedRequests :: NodeState -> [(SequenceNumber, Request)]
decidedRequests st =
  [ (s, r)
  | (s,d,r,ps,cs) <- nsLog st
  , length ps >= 2 * f + 1
  , length cs >= 2 * f + 1
  ]

--------------------------------------------------------------------
-- Deterministic simulation of a single request across the whole
-- node set.  All messages are broadcast instantly (no network model).
--------------------------------------------------------------------
simulateRequest :: [NodeId] -> Request -> [(NodeId, NodeState)]
simulateRequest nodes req =
  let
    -- 1. All nodes start from the same initial state
    initStates :: [(NodeId, NodeState)]
    initStates = map (\nid -> (nid, initialState nid)) nodes

    -- 2. Primary (view 0) creates the PrePrepare message
    primaryId   = 0
    seqNum      = 1
    ppMsg       = PrePrepare 0 seqNum (digest req) req primaryId

    -- 3. Deliver PrePrepare to every node
    afterPP = map (\(nid, st) -> (nid, processMessage st ppMsg)) initStates

    -- 4. Each node (including the primary) broadcasts a Prepare
    afterPrepare = foldl broadcastPrepare afterPP nodes
      where
        broadcastPrepare sts n =
          let prep = Prepare 0 seqNum (digest req) n
          in map (\(nid, st) -> (nid, processMessage st prep)) sts

    -- 5. Each node broadcasts a Commit
    afterCommit = foldl broadcastCommit afterPrepare nodes
      where
        broadcastCommit sts n =
          let com = Commit 0 seqNum (digest req) n
          in map (\(nid, st) -> (nid, processMessage st com)) sts
  in
    afterCommit
