module Types where

-- Basic identifiers
type NodeId          = Int
type ViewNumber      = Int
type SequenceNumber  = Int
type Digest          = String

-- Client request
data Request = Request
  { reqClient    :: Int
  , reqOperation :: String
  } deriving (Eq, Show)

-- PBFT messages (simplified)
data Message
  = PrePrepare
      { ppView    :: ViewNumber
      , ppSeq     :: SequenceNumber
      , ppDigest  :: Digest
      , ppRequest :: Request
      , ppPrimary :: NodeId
      }
  | Prepare
      { prView   :: ViewNumber
      , prSeq    :: SequenceNumber
      , prDigest :: Digest
      , prNode   :: NodeId
      }
  | Commit
      { cmView   :: ViewNumber
      , cmSeq    :: SequenceNumber
      , cmDigest :: Digest
      , cmNode   :: NodeId
      }
  deriving (Eq, Show)

-- Persistent log entry for a single sequence number
type LogEntry = ( SequenceNumber   -- ^ sequence number
                , Digest           -- ^ request digest
                , Request          -- ^ original request
                , [NodeId]         -- ^ nodes that sent Prepare
                , [NodeId]         -- ^ nodes that sent Commit
                )

-- Per‑node state (pure, immutable)
data NodeState = NodeState
  { nsNodeId :: NodeId
  , nsView   :: ViewNumber
  , nsLog    :: [LogEntry]   -- ^ ordered by most recent first
  } deriving (Eq, Show)

-- Grouped multilayer topology (pure data, not used by the core algorithm)
type Group = [NodeId]
type Layer = [Group]
