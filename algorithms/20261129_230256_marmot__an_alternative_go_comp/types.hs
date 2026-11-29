module Types where

import qualified Data.Map.Strict as Map

-- | Primitive values supported by the language.
data Value
    = VInt  Int
    | VBool Bool
    deriving (Eq, Show)

-- | Binary operators.
data BinOp
    = Add | Sub | Mul | Div
    | Eq  | Lt
    | And | Or
    deriving (Eq, Show)

-- | Expressions.
data Expr
    = EVal Value                 -- ^ literal
    | EVar String                -- ^ variable reference
    | EBin BinOp Expr Expr       -- ^ binary operation
    deriving (Eq, Show)

-- | Statements.
data Stmt
    = SAssign String Expr        -- ^ variable assignment
    | SIf Expr [Stmt] [Stmt]     -- ^ if-then-else
    | SWhile Expr [Stmt]         -- ^ while loop
    | SSeq [Stmt]                -- ^ sequence (syntactic sugar)
    | SExpr Expr                 -- ^ expression evaluated for side‑effects (e.g. function call)
    | SPrint Expr                -- ^ print expression (collects output)
    deriving (Eq, Show)

-- | Environment mapping variable names to values.
type Env = Map.Map String Value
