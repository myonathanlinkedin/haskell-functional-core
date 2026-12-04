module Types where

-- | An edit operation between two characters.
data EditOp
    = Insert Char          -- ^ Insert a character into the source.
    | Delete Char          -- ^ Delete a character from the source.
    | Substitute Char Char -- ^ Replace a character with another.
    | Match Char           -- ^ Characters are equal; no cost.
    deriving (Eq, Show)

-- | The edit distance (non‑negative integer).
type Distance = Int
