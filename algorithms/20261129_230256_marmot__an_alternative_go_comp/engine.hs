module Engine where

import Types
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)

-- | Evaluate a binary operation on two values.
evalBinOp :: BinOp -> Value -> Value -> Value
evalBinOp op (VInt a) (VInt b) = case op of
    Add -> VInt (a + b)
    Sub -> VInt (a - b)
    Mul -> VInt (a * b)
    Div -> if b == 0
              then error "division by zero"
              else VInt (a `div` b)
    Eq  -> VBool (a == b)
    Lt  -> VBool (a < b)
    _   -> error $ "invalid integer binary operator: " ++ show op
evalBinOp op (VBool a) (VBool b) = case op of
    And -> VBool (a && b)
    Or  -> VBool (a || b)
    Eq  -> VBool (a == b)
    _   -> error $ "invalid boolean binary operator: " ++ show op
evalBinOp op _ _ = error $ "type mismatch in binary operator: " ++ show op

-- | Evaluate an expression in a given environment.
evalExpr :: Env -> Expr -> Value
evalExpr _   (EVal v)       = v
evalExpr env (EVar x)       = fromMaybe (error $ "unbound variable: " ++ x) (Map.lookup x env)
evalExpr env (EBin op l r)  = evalBinOp op (evalExpr env l) (evalExpr env r)

-- | Execute a single statement.
-- Returns the new environment and a list of printed strings (in order).
execStmt :: Env -> Stmt -> (Env, [String])
execStmt env (SAssign name e) =
    let v = evalExpr env e
    in (Map.insert name v env, [])
execStmt env (SIf cond thn els) =
    case evalExpr env cond of
        VBool True  -> execBlock env thn
        VBool False -> execBlock env els
        _           -> error "condition of if is not a boolean"
execStmt env (SWhile cond body) = loop env
  where
    loop e = case evalExpr e cond of
        VBool True  ->
            let (e', out) = execBlock e body
                (e'', out') = loop e'
            in (e'', out ++ out')
        VBool False -> (e, [])
        _           -> error "condition of while is not a boolean"
execStmt env (SSeq stmts) = execBlock env stmts
execStmt env (SExpr e) = let _ = evalExpr env e in (env, [])
execStmt env (SPrint e) =
    let v = evalExpr env e
    in (env, [show v])

-- | Execute a list of statements (a block).
execBlock :: Env -> [Stmt] -> (Env, [String])
execBlock = foldl step (,) where
    step (e, out) stmt =
        let (e', out') = execStmt e stmt
        in (e', out ++ out')

-- | Run a whole program (list of top‑level statements).
runProgram :: [Stmt] -> (Env, [String])
runProgram = execBlock Map.empty
