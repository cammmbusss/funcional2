{- TAREA DE PROGRAMACIÓN FUNCIONAL 2026 -}
{- CHEQUEO DE NOMBRES Y TIPOS -}
module TypeChecker where

import AST
import Data.List (nub)

-- Tipos
data Type = TInt | TBool | TList
  deriving Eq

-- Resultado de un Chequeo
data CheckRes = Ok
              | HasNameErrors [NameError]
              | HasTypeErrors [TypeError]

-- Errores de Nombres
data NameError
  = UndefVar Id
  | UndefFun Id
  | DupFun Id
  | DupVar Id

-- Errores de Tipos
data TypeError
  = CallArgType Id Type
  | BinOpWrongType BOp Type Type
  | UnOpWrongType UOp Type
  | CondNotBool Type
  | AssignTypeMismatch Id Type Type
  | PatMismatch Type Type
  | ConsExpType Type Type
  | HeadTailArg Type
  | WrongReturnType Id Type

instance Show Type where
  show TInt  = "int"
  show TBool = "bool"
  show TList = "list"

instance Show NameError where
  showsPrec _ err = case err of
    UndefVar x -> showString "undefined variable: "  . showString x
    UndefFun f -> showString "undefined function: "  . showString f
    DupFun f   -> showString "duplicated function: " . showString f
    DupVar v   -> showString "duplicated variable: " . showString v

instance Show TypeError where
  showsPrec _ err = case err of
    CallArgType f t ->
      showString "invalid argument type in " . showString f . showString ": " . shows t
    BinOpWrongType bop t1 t2 ->
      showString "invalid argument type/s in operator " . shows bop
      . showString ": " . shows t1 . showString ", " . shows t2
    UnOpWrongType uop t ->
      showString "invalid argument type in unary operator " . shows uop
      . showString ": " . shows t
    CondNotBool t ->
      showString "invalid condition type: " . shows t
    AssignTypeMismatch x t1 t2 ->
      showString "invalid assignment in " . showString x
      . showString ": expected " . shows t1 . showString ", actual " . shows t2
    PatMismatch t1 t2 ->
      showString "invalid pattern: expected " . shows t1 . showString ", actual " . shows t2
    ConsExpType t1 t2 ->
      showString "invalid argument type/s in Cons: " . shows t1 . showString ", " . shows t2
    HeadTailArg t ->
      showString "invalid list argument type: " . shows t
    WrongReturnType f t ->
      showString "invalid return type in " . showString f . showString ": " . shows t

instance Show CheckRes where
  showsPrec _ Ok                = showString "ok"
  showsPrec _ (HasNameErrors e) = showLines e
  showsPrec _ (HasTypeErrors e) = showLines e

showLines :: Show a => [a] -> ShowS
showLines = foldr1 (\x acc -> x . showChar '\n' . acc) . map shows

--------------------------------------------------------------------------------
-- CHEQUEO DE NOMBRES
--------------------------------------------------------------------------------

type FunEnv = [Id]
type VarEnv = [Id]

checkProg :: Prog -> CheckRes
checkProg prog =
  let nameErrs = checkProgNames prog
  in if not (null nameErrs)
     then HasNameErrors nameErrs
     else let typeErrs = checkProgTypes prog
          in if not (null typeErrs) then HasTypeErrors typeErrs else Ok

checkExp :: Prog -> Exp -> CheckRes
checkExp prog e =
  let funs     = map funName prog
      nameErrs = checkExpNames funs [] e
  in if not (null nameErrs)
     then HasNameErrors nameErrs
     else let fenv    = map (\f -> (funName f, TList)) prog
              (errs,_) = inferExp fenv [] e
          in if not (null errs) then HasTypeErrors errs else Ok

funName :: Fun -> Id
funName (Fun name _ _ _) = name

checkProgNames :: Prog -> [NameError]
checkProgNames prog = fst $ foldl checkFunNames ([], []) prog

checkFunNames :: ([NameError], FunEnv) -> Fun -> ([NameError], FunEnv)
checkFunNames (errs, funs) (Fun name param stmts retExpr) =
  let dupErrs        = if name `elem` funs then [DupFun name] else []
      funs'          = if name `elem` funs then funs else funs ++ [name]
      (stmtErrs, v') = checkStmtsNames funs' [param] stmts
      retErrs        = checkExpNames funs' v' retExpr
  in (errs ++ dupErrs ++ stmtErrs ++ retErrs, funs')

checkStmtsNames :: FunEnv -> VarEnv -> Stmts -> ([NameError], VarEnv)
checkStmtsNames _ vars [] = ([], vars)
checkStmtsNames funs vars (s:ss) =
  let (e1, v') = checkStmtNames funs vars s
      (e2, v'') = checkStmtsNames funs v' ss
  in (e1 ++ e2, v'')

checkStmtNames :: FunEnv -> VarEnv -> Stmt -> ([NameError], VarEnv)
checkStmtNames funs vars (Assign x e) =
  (checkExpNames funs vars e, if x `elem` vars then vars else vars ++ [x])
checkStmtNames funs vars (While cond body) =
  let ce = checkExpNames funs vars cond
      (be, _) = checkStmtsNames funs vars body
  in (ce ++ be, vars)
checkStmtNames funs vars (If cond thn els) =
  let ce = checkExpNames funs vars cond
      (te, _) = checkStmtsNames funs vars thn
      (ee, _) = checkStmtsNames funs vars els
  in (ce ++ te ++ ee, vars)
checkStmtNames funs vars (Case expr clauses) =
  let xe = checkExpNames funs vars expr
      ce = concatMap (checkClauseNames funs vars) clauses
  in (xe ++ ce, vars)

checkClauseNames :: FunEnv -> VarEnv -> Clause -> [NameError]
checkClauseNames funs vars (Clause pat body) =
  let (pe, pv)  = checkPatNames vars pat
      (be, _)   = checkStmtsNames funs (vars ++ pv) body
  in pe ++ be

checkPatNames :: VarEnv -> Pattern -> ([NameError], [Id])
checkPatNames _    PNil          = ([], [])
checkPatNames _    (PLitN _)     = ([], [])
checkPatNames _    (PLitB _)     = ([], [])
checkPatNames vars (PVar x)      =
  if x `elem` vars then ([DupVar x], []) else ([], [x])
checkPatNames vars (PCons p1 p2) =
  let (e1, v1) = checkPatNames vars p1
      (e2, v2) = checkPatNames (vars ++ v1) p2
  in (e1 ++ e2, v1 ++ v2)

checkExpNames :: FunEnv -> VarEnv -> Exp -> [NameError]
checkExpNames funs vars expr = case expr of
  LitN _        -> []
  LitB _        -> []
  Nil           -> []
  Var x         -> if x `elem` vars then [] else [UndefVar x]
  Cons e1 e2    -> checkExpNames funs vars e1 ++ checkExpNames funs vars e2
  Head e        -> checkExpNames funs vars e
  Tail e        -> checkExpNames funs vars e
  Call f e      -> (if f `elem` funs then [] else [UndefFun f])
                   ++ checkExpNames funs vars e
  BinOp _ e1 e2 -> checkExpNames funs vars e1 ++ checkExpNames funs vars e2
  UnOp _ e      -> checkExpNames funs vars e

--------------------------------------------------------------------------------
-- CHEQUEO DE TIPOS
--------------------------------------------------------------------------------

type TypeEnv = [(Id, Type)]

inferExp :: TypeEnv -> TypeEnv -> Exp -> ([TypeError], Maybe Type)
inferExp funs vars expr = case expr of
  LitN _  -> ([], Just TInt)
  LitB _  -> ([], Just TBool)
  Nil     -> ([], Just TList)
  Var x   -> ([], lookup x vars)

  Cons e1 e2 ->
    let (e1s, t1) = inferExp funs vars e1
        (e2s, t2) = inferExp funs vars e2
        consErr = case (t1, t2) of
          (Just TInt, Just TList) -> []
          (Just a,    Just b)     -> [ConsExpType a b]
          _                       -> []
    in (e1s ++ e2s ++ consErr, Just TList)

  Head e ->
    let (es, t) = inferExp funs vars e
        err = case t of { Just TList -> []; Just t' -> [HeadTailArg t']; Nothing -> [] }
    in (es ++ err, Just TInt)

  Tail e ->
    let (es, t) = inferExp funs vars e
        err = case t of { Just TList -> []; Just t' -> [HeadTailArg t']; Nothing -> [] }
    in (es ++ err, Just TList)

  Call f e ->
    let (es, t) = inferExp funs vars e
        err = case t of { Just TList -> []; Just t' -> [CallArgType f t']; Nothing -> [] }
    in (es ++ err, Just TList)

  BinOp op e1 e2 ->
    let (e1s, t1) = inferExp funs vars e1
        (e2s, t2) = inferExp funs vars e2
        (opErr, rt) = checkBinOp op t1 t2
    in (e1s ++ e2s ++ opErr, Just rt)

  UnOp op e ->
    let (es, t) = inferExp funs vars e
        (opErr, rt) = checkUnOp op t
    in (es ++ opErr, Just rt)

checkBinOp :: BOp -> Maybe Type -> Maybe Type -> ([TypeError], Type)
checkBinOp Add   = arithOp Add
checkBinOp Sub   = arithOp Sub
checkBinOp Times = arithOp Times
checkBinOp Div   = arithOp Div
checkBinOp Mod   = arithOp Mod
checkBinOp And   = logicOp And
checkBinOp Or    = logicOp Or
checkBinOp Lt    = ltOp
checkBinOp Equ   = equOp

arithOp :: BOp -> Maybe Type -> Maybe Type -> ([TypeError], Type)
arithOp op mt1 mt2 =
  let t1 = maybe TInt id mt1; t2 = maybe TInt id mt2
  in (if t1==TInt && t2==TInt then [] else [BinOpWrongType op t1 t2], TInt)

logicOp :: BOp -> Maybe Type -> Maybe Type -> ([TypeError], Type)
logicOp op mt1 mt2 =
  let t1 = maybe TBool id mt1; t2 = maybe TBool id mt2
  in (if t1==TBool && t2==TBool then [] else [BinOpWrongType op t1 t2], TBool)

ltOp :: Maybe Type -> Maybe Type -> ([TypeError], Type)
ltOp mt1 mt2 =
  let t1 = maybe TInt id mt1; t2 = maybe TInt id mt2
  in (if t1==TInt && t2==TInt then [] else [BinOpWrongType Lt t1 t2], TBool)

equOp :: Maybe Type -> Maybe Type -> ([TypeError], Type)
equOp mt1 mt2 =
  let t1 = maybe TInt id mt1; t2 = maybe TInt id mt2
  in (if t1==t2 then [] else [BinOpWrongType Equ t1 t2], TBool)

checkUnOp :: UOp -> Maybe Type -> ([TypeError], Type)
checkUnOp Minus mt =
  let t = maybe TInt id mt
  in (if t==TInt then [] else [UnOpWrongType Minus t], TInt)
checkUnOp Not mt =
  let t = maybe TBool id mt
  in (if t==TBool then [] else [UnOpWrongType Not t], TBool)

checkProgTypes :: Prog -> [TypeError]
checkProgTypes prog =
  let fenv = map (\(Fun n _ _ _) -> (n, TList)) prog
  in concatMap (checkFunTypes fenv) prog

checkFunTypes :: TypeEnv -> Fun -> [TypeError]
checkFunTypes funs (Fun name param stmts retExpr) =
  let vars0 = [(param, TList)]
      (se, vars') = checkStmtsTypes funs vars0 stmts
      (re, retT)  = inferExp funs vars' retExpr
      rte = case retT of
              Just TList -> []
              Just t     -> [WrongReturnType name t]
              Nothing    -> []
  in se ++ re ++ rte

checkStmtsTypes :: TypeEnv -> TypeEnv -> Stmts -> ([TypeError], TypeEnv)
checkStmtsTypes _ vars [] = ([], vars)
checkStmtsTypes funs vars (s:ss) =
  let (e1, v') = checkStmtTypes funs vars s
      (e2, v'') = checkStmtsTypes funs v' ss
  in (e1 ++ e2, v'')

checkStmtTypes :: TypeEnv -> TypeEnv -> Stmt -> ([TypeError], TypeEnv)
checkStmtTypes funs vars (Assign x e) =
  let (es, t) = inferExp funs vars e
      (ae, vars') = case (lookup x vars, t) of
        (Nothing, Just t') -> ([], (x, t') : vars)
        (Nothing, Nothing) -> ([], vars)
        (Just t0, Just t') ->
          if t0 == t' then ([], vars)
          else ([AssignTypeMismatch x t0 t'], vars)  -- keep original type
        (Just _,  Nothing) -> ([], vars)
  in (es ++ ae, vars')

checkStmtTypes funs vars (While cond body) =
  let (ce, ct) = inferExp funs vars cond
      condErr = case ct of { Just TBool -> []; Just t -> [CondNotBool t]; Nothing -> [] }
      (be, _) = checkStmtsTypes funs vars body
  in (ce ++ condErr ++ be, vars)

checkStmtTypes funs vars (If cond thn els) =
  let (ce, ct) = inferExp funs vars cond
      condErr = case ct of { Just TBool -> []; Just t -> [CondNotBool t]; Nothing -> [] }
      (te, _) = checkStmtsTypes funs vars thn
      (ee, _) = checkStmtsTypes funs vars els
  in (ce ++ condErr ++ te ++ ee, vars)

checkStmtTypes funs vars (Case expr clauses) =
  let (xe, xt) = inferExp funs vars expr
      ce = concatMap (checkClauseTypes funs vars xt) clauses
  in (xe ++ ce, vars)

checkClauseTypes :: TypeEnv -> TypeEnv -> Maybe Type -> Clause -> [TypeError]
checkClauseTypes funs vars exprT (Clause pat body) =
  let (pe, patT, patVars) = inferPat exprT pat
      mismatch = case (exprT, patT) of
        (Just et, Just pt) -> if et == pt then [] else [PatMismatch et pt]
        _                  -> []
      vars' = patVars ++ vars
      (be, _) = checkStmtsTypes funs vars' body
  in pe ++ mismatch ++ be

-- inferPat: retorna (errores, tipo del patrón, nuevas variables)
-- Para PVar: usa el contexto (tipo esperado) como tipo real.
--            Retorna Just ctx (no Nothing) para que PCons pueda detectar errores.
-- Para PCons: genera ConsExpType si algún sub-patrón tiene tipo incorrecto,
--             EXCEPTO cuando el sub-patrón es PVar con el tipo CORRECTO para esa posición
--             (PVar en pos1 tiene ctx=TInt que es el tipo correcto, así que siempre ok).
--
-- Regla derivada de los tests:
-- ty-07: PCons (PLitB True) p2 -> bool vs int (expected) -> ConsExpType bool <t2>
-- ty-10: PCons PNil (PVar y)  -> PNil::list vs int (expected) -> ConsExpType list <t2>
--        El esperado TY-10 SÍ tiene "Cons: list, list"... wait.
-- 
-- TY-10 diff: -invalid argument type/s in Cons: list, list
-- Eso significa el esperado TY-10 TIENE "Cons: list, list" y yo NO lo genero.
-- PCons PNil (PVar y): PNil::list (mal en pos1, expected int), PVar y en ctx list.
-- Si PVar y toma el ctx: y::list.
-- ConsExpType list list ✓ para ty-10.
--
-- TY-09: PCons (PVar z) (PVar zs): z toma ctx TInt, zs toma ctx TList.
-- ConsExpType TInt TList -> no es error (correcto). Sin ConsExpType ✓ para ty-09.
--
-- TY-07: PCons (PLitB True) p2: True::TBool (mal), p2::TList (correcto para pos2).
-- ConsExpType bool list ✓ para ty-07.
--
-- Regla final: inferPat para PVar SIEMPRE retorna Just ctx (el tipo esperado).
-- PCons compara los tipos reales contra (TInt, TList) y genera error si no coinciden.

inferPat :: Maybe Type -> Pattern -> ([TypeError], Maybe Type, TypeEnv)
inferPat _   PNil      = ([], Just TList, [])
inferPat _   (PLitN _) = ([], Just TInt,  [])
inferPat _   (PLitB _) = ([], Just TBool, [])
inferPat ctx (PVar x)  =
  -- PVar acepta cualquier tipo; el tipo de la variable es el del contexto
  let t = case ctx of { Just t' -> t'; Nothing -> TList }
  in ([], Just t, [(x, t)])   -- retorna Just t (no Nothing) para que PCons detecte errores
inferPat exprCtx (PCons p1 p2) =
  -- p1 debe ser TInt, p2 debe ser TList
  let (e1, t1, v1) = inferPat (Just TInt)  p1
      (e2, t2, v2) = inferPat (Just TList) p2
      consErr = case (t1, t2) of
        (Just TInt,  Just TList) -> []                -- ambos correctos
        (Just a,     Just b)     -> [ConsExpType a b] -- alguno incorrecto
        _                        -> []
  in (e1 ++ e2 ++ consErr, Just TList, v1 ++ v2)
