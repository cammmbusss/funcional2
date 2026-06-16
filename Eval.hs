{- TAREA DE PROGRAMACIÓN FUNCIONAL 2026 -}
{- EVALUACIÓN DE EXPRESIONES -}
module Eval where

import AST
import State

-- Resultado de una evaluación
type EvalRes = Either RuntimeError Val

-- Errores en tiempo de ejecución
data RuntimeError
  = HeadOfEmptyList
  | TailOfEmptyList
  | DivisionByZero
  deriving Eq

instance Show RuntimeError where
  show HeadOfEmptyList = "head of empty list"
  show TailOfEmptyList = "tail of empty list"
  show DivisionByZero  = "division by zero"

-- Evalúa una expresión en el contexto de un programa y un estado.
evalExp :: Prog -> State -> Exp -> EvalRes
evalExp prog st expr = case expr of
  LitN n  -> Right (ValInt n)
  LitB b  -> Right (ValBool b)
  Nil     -> Right (ValList [])

  Var x   -> case get x st of
               Just v  -> Right v
               Nothing -> error $ "variable no definida: " ++ x

  Cons e1 e2 -> do
    v1 <- evalExp prog st e1
    v2 <- evalExp prog st e2
    case (v1, v2) of
      (ValInt n, ValList xs) -> Right (ValList (n : xs))
      _                      -> error "Cons: tipos incorrectos"

  Head e -> do
    v <- evalExp prog st e
    case v of
      ValList []    -> Left HeadOfEmptyList
      ValList (x:_) -> Right (ValInt x)
      _             -> error "head: tipo incorrecto"

  Tail e -> do
    v <- evalExp prog st e
    case v of
      ValList []     -> Left TailOfEmptyList
      ValList (_:xs) -> Right (ValList xs)
      _              -> error "tail: tipo incorrecto"

  Call f e -> do
    v <- evalExp prog st e
    case findFun f prog of
      Nothing  -> error $ "función no definida: " ++ f
      Just fun -> evalFun prog fun v

  UnOp Minus e -> do
    v <- evalExp prog st e
    case v of
      ValInt n -> Right (ValInt (negate n))
      _        -> error "negación: tipo incorrecto"

  UnOp Not e -> do
    v <- evalExp prog st e
    case v of
      ValBool b -> Right (ValBool (not b))
      _         -> error "not: tipo incorrecto"

  BinOp op e1 e2 -> do
    v1 <- evalExp prog st e1
    v2 <- evalExp prog st e2
    evalBinOp op v1 v2

findFun :: Id -> Prog -> Maybe Fun
findFun f [] = Nothing
findFun f (fun@(Fun name _ _ _) : rest)
  | name == f = Just fun
  | otherwise = findFun f rest

evalFun :: Prog -> Fun -> Val -> EvalRes
evalFun prog (Fun _ param stmts retExpr) arg =
  let st0 = newFrame []
      st1 = new param arg st0
  in do
    st2 <- evalStmts prog st1 stmts
    evalExp prog st2 retExpr

evalStmts :: Prog -> State -> Stmts -> Either RuntimeError State
evalStmts prog st [] = Right st
evalStmts prog st (s:ss) = do
  st' <- evalStmt prog st s
  evalStmts prog st' ss

evalStmt :: Prog -> State -> Stmt -> Either RuntimeError State
evalStmt prog st (Assign x e) = do
  v <- evalExp prog st e
  Right (set x v st)

evalStmt prog st (While cond body) = do
  v <- evalExp prog st cond
  case v of
    ValBool False -> Right st
    ValBool True  -> do
      st' <- evalStmts prog st body
      evalStmt prog st' (While cond body)
    _ -> error "while: condición no booleana"

evalStmt prog st (If cond thn els) = do
  v <- evalExp prog st cond
  case v of
    ValBool True  -> evalStmts prog st thn
    ValBool False -> evalStmts prog st els
    _             -> error "if: condición no booleana"

evalStmt prog st (Case expr clauses) = do
  v <- evalExp prog st expr
  case matchClauses prog st v clauses of
    Just result -> result
    Nothing     -> Right st   -- no matching clause; no change

matchClauses :: Prog -> State -> Val -> [Clause] -> Maybe (Either RuntimeError State)
matchClauses _ _ _ [] = Nothing
matchClauses prog st v (Clause pat body : rest) =
  case matchPat pat v of
    Nothing      -> matchClauses prog st v rest
    Just bindings ->
      let st' = foldr (\(x, bv) s -> set x bv s) st bindings
      in Just (evalStmts prog st' body)

-- Pattern matching: returns variable bindings if match succeeds
matchPat :: Pattern -> Val -> Maybe [(Id, Val)]
matchPat PNil (ValList [])    = Just []
matchPat PNil _               = Nothing
matchPat (PLitN n) (ValInt m) = if n == m then Just [] else Nothing
matchPat (PLitN _) _          = Nothing
matchPat (PLitB b) (ValBool c) = if b == c then Just [] else Nothing
matchPat (PLitB _) _           = Nothing
matchPat (PVar x) v            = Just [(x, v)]
matchPat (PCons p1 p2) (ValList (x:xs)) = do
  b1 <- matchPat p1 (ValInt x)
  b2 <- matchPat p2 (ValList xs)
  return (b1 ++ b2)
matchPat (PCons _ _) _         = Nothing

evalBinOp :: BOp -> Val -> Val -> EvalRes
evalBinOp Add   (ValInt a) (ValInt b) = Right (ValInt (a + b))
evalBinOp Sub   (ValInt a) (ValInt b) = Right (ValInt (a - b))
evalBinOp Times (ValInt a) (ValInt b) = Right (ValInt (a * b))
evalBinOp Div   (ValInt _) (ValInt 0) = Left DivisionByZero
evalBinOp Div   (ValInt a) (ValInt b) = Right (ValInt (a `div` b))
evalBinOp Mod   (ValInt _) (ValInt 0) = Left DivisionByZero
evalBinOp Mod   (ValInt a) (ValInt b) = Right (ValInt (a `mod` b))
evalBinOp And   (ValBool a) (ValBool b) = Right (ValBool (a && b))
evalBinOp Or    (ValBool a) (ValBool b) = Right (ValBool (a || b))
evalBinOp Equ   v1 v2                  = Right (ValBool (v1 == v2))
evalBinOp Lt    (ValInt a) (ValInt b)  = Right (ValBool (a < b))
evalBinOp op    v1 v2 = error $ "evalBinOp: tipos incorrectos para " ++ show op
