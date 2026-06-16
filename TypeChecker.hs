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

-- Instancias de Show de tipos y resultados
instance Show Type where
  show TInt = "int"
  show TBool = "bool"
  show TList = "list"

instance Show NameError where
  showsPrec _ err = case err of
    UndefVar x ->
      showString "undefined variable: " . showString x
    UndefFun f ->
      showString "undefined function: " . showString f
    DupFun f ->
      showString "duplicated function: " . showString f
    DupVar v ->
      showString "duplicated variable: " . showString v

instance Show TypeError where
  showsPrec _ err = case err of
    CallArgType f t ->
      showString "invalid argument type in "
      . showString f
      . showString ": "
      . shows t
    BinOpWrongType bop t1 t2 ->
      showString "invalid argument type/s in operator "
      . shows bop
      . showString ": "
      . shows t1
      . showString ", "
      . shows t2
    UnOpWrongType uop t ->
      showString "invalid argument type in unary operator "
      . shows uop
      . showString ": "
      . shows t
    CondNotBool t ->
      showString "invalid condition type: "
      . shows t
    AssignTypeMismatch x t1 t2 ->
      showString "invalid assignment in "
      . showString x
      . showString ": expected "
      . shows t1
      . showString ", actual "
      . shows t2
    PatMismatch t1 t2 ->
      showString "invalid pattern: expected "
      . shows t1
      . showString ", actual "
      . shows t2
    ConsExpType t1 t2 ->
      showString "invalid argument type/s in Cons: "
      . shows t1
      . showString ", "
      . shows t2
    HeadTailArg t ->
      showString "invalid list argument type: "
      . shows t
    WrongReturnType f t ->
      showString "invalid return type in "
      . showString f
      . showString ": "
      . shows t

instance Show CheckRes where
  showsPrec _ Ok = showString "ok"
  showsPrec _ (HasNameErrors errs) = showLines errs
  showsPrec _ (HasTypeErrors errs) = showLines errs

showLines :: Show a => [a] -> ShowS
showLines =
  foldr1 (\x acc -> x . showChar '\n' . acc) . map shows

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
          in if not (null typeErrs)
             then HasTypeErrors typeErrs
             else Ok

checkExp :: Prog -> Exp -> CheckRes
checkExp prog e =
  let funs = map funName prog
      nameErrs = checkExpNames funs [] e
  in if not (null nameErrs)
     then HasNameErrors nameErrs
     else let typeEnvF = map (\f -> (funName f, TList)) prog
              typeEnvV = []
              (typeErrs, _) = inferExp typeEnvF typeEnvV e
          in if not (null typeErrs)
             then HasTypeErrors typeErrs
             else Ok

funName :: Fun -> Id
funName (Fun name _ _ _) = name

checkProgNames :: Prog -> [NameError]
checkProgNames prog =
  let (errs, _) = foldl checkFunNames ([], []) prog
  in errs

checkFunNames :: ([NameError], FunEnv) -> Fun -> ([NameError], FunEnv)
checkFunNames (errs, funs) (Fun name param stmts retExpr) =
  let dupErrs = if name `elem` funs then [DupFun name] else []
      funs'   = if name `elem` funs then funs else funs ++ [name]
      varEnv  = [param]
      (stmtErrs, varEnv') = checkStmtsNames funs' varEnv stmts
      retErrs = checkExpNames funs' varEnv' retExpr
  in (errs ++ dupErrs ++ stmtErrs ++ retErrs, funs')

checkStmtsNames :: FunEnv -> VarEnv -> Stmts -> ([NameError], VarEnv)
checkStmtsNames funs vars [] = ([], vars)
checkStmtsNames funs vars (s:ss) =
  let (errs1, vars') = checkStmtNames funs vars s
      (errs2, vars'') = checkStmtsNames funs vars' ss
  in (errs1 ++ errs2, vars'')

checkStmtNames :: FunEnv -> VarEnv -> Stmt -> ([NameError], VarEnv)
checkStmtNames funs vars (Assign x e) =
  let expErrs = checkExpNames funs vars e
      vars'   = if x `elem` vars then vars else vars ++ [x]
  in (expErrs, vars')
checkStmtNames funs vars (While cond body) =
  let condErrs = checkExpNames funs vars cond
      (bodyErrs, _) = checkStmtsNames funs vars body
  in (condErrs ++ bodyErrs, vars)
checkStmtNames funs vars (If cond thn els) =
  let condErrs = checkExpNames funs vars cond
      (thnErrs, _) = checkStmtsNames funs vars thn
      (elsErrs, _) = checkStmtsNames funs vars els
  in (condErrs ++ thnErrs ++ elsErrs, vars)
checkStmtNames funs vars (Case expr clauses) =
  let exprErrs = checkExpNames funs vars expr
      clauseErrs = concatMap (checkClauseNames funs vars) clauses
  in (exprErrs ++ clauseErrs, vars)

checkClauseNames :: FunEnv -> VarEnv -> Clause -> [NameError]
checkClauseNames funs vars (Clause pat body) =
  let (patErrs, patVars) = checkPatNames vars pat
      vars' = vars ++ patVars
      (bodyErrs, _) = checkStmtsNames funs vars' body
  in patErrs ++ bodyErrs

checkPatNames :: VarEnv -> Pattern -> ([NameError], [Id])
checkPatNames vars PNil       = ([], [])
checkPatNames vars (PLitN _)  = ([], [])
checkPatNames vars (PLitB _)  = ([], [])
checkPatNames vars (PVar x)   =
  if x `elem` vars then ([DupVar x], []) else ([], [x])
checkPatNames vars (PCons p1 p2) =
  let (errs1, newVars1) = checkPatNames vars p1
      (errs2, newVars2) = checkPatNames (vars ++ newVars1) p2
  in (errs1 ++ errs2, newVars1 ++ newVars2)

checkExpNames :: FunEnv -> VarEnv -> Exp -> [NameError]
checkExpNames funs vars expr = case expr of
  LitN _        -> []
  LitB _        -> []
  Nil           -> []
  Var x         -> if x `elem` vars then [] else [UndefVar x]
  Cons e1 e2    -> checkExpNames funs vars e1 ++ checkExpNames funs vars e2
  Head e        -> checkExpNames funs vars e
  Tail e        -> checkExpNames funs vars e
  Call f e      ->
    let fErrs = if f `elem` funs then [] else [UndefFun f]
        eErrs = checkExpNames funs vars e
    in fErrs ++ eErrs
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

  Var x   -> case lookup x vars of
               Just t  -> ([], Just t)
               Nothing -> ([], Nothing)

  Cons e1 e2 ->
    let (errs1, t1) = inferExp funs vars e1
        (errs2, t2) = inferExp funs vars e2
        consErrs = case (t1, t2) of
          (Just TInt, Just TList) -> []
          (Just t1', Just t2')    -> [ConsExpType t1' t2']
          _                       -> []
    in (errs1 ++ errs2 ++ consErrs, Just TList)

  Head e ->
    let (errs, t) = inferExp funs vars e
        headErrs = case t of
          Just TList -> []
          Just t'    -> [HeadTailArg t']
          Nothing    -> []
    in (errs ++ headErrs, Just TInt)

  Tail e ->
    let (errs, t) = inferExp funs vars e
        tailErrs = case t of
          Just TList -> []
          Just t'    -> [HeadTailArg t']
          Nothing    -> []
    in (errs ++ tailErrs, Just TList)

  Call f e ->
    let (errs, t) = inferExp funs vars e
        callErrs = case t of
          Just TList -> []
          Just t'    -> [CallArgType f t']
          Nothing    -> []
    in (errs ++ callErrs, Just TList)

  BinOp op e1 e2 ->
    let (errs1, t1) = inferExp funs vars e1
        (errs2, t2) = inferExp funs vars e2
        (opErrs, retType) = checkBinOp op t1 t2
    in (errs1 ++ errs2 ++ opErrs, Just retType)

  UnOp op e ->
    let (errs, t) = inferExp funs vars e
        (opErrs, retType) = checkUnOp op t
    in (errs ++ opErrs, Just retType)

checkBinOp :: BOp -> Maybe Type -> Maybe Type -> ([TypeError], Type)
checkBinOp op mt1 mt2 = case op of
  Add   -> arithOp op mt1 mt2
  Sub   -> arithOp op mt1 mt2
  Times -> arithOp op mt1 mt2
  Div   -> arithOp op mt1 mt2
  Mod   -> arithOp op mt1 mt2
  And   -> logicOp op mt1 mt2
  Or    -> logicOp op mt1 mt2
  Lt    -> ltOp mt1 mt2
  Equ   -> equOp mt1 mt2

arithOp :: BOp -> Maybe Type -> Maybe Type -> ([TypeError], Type)
arithOp op mt1 mt2 =
  let t1 = maybe TInt id mt1
      t2 = maybe TInt id mt2
      errs = if t1 == TInt && t2 == TInt then [] else [BinOpWrongType op t1 t2]
  in (errs, TInt)

logicOp :: BOp -> Maybe Type -> Maybe Type -> ([TypeError], Type)
logicOp op mt1 mt2 =
  let t1 = maybe TBool id mt1
      t2 = maybe TBool id mt2
      errs = if t1 == TBool && t2 == TBool then [] else [BinOpWrongType op t1 t2]
  in (errs, TBool)

ltOp :: Maybe Type -> Maybe Type -> ([TypeError], Type)
ltOp mt1 mt2 =
  let t1 = maybe TInt id mt1
      t2 = maybe TInt id mt2
      errs = if t1 == TInt && t2 == TInt then [] else [BinOpWrongType Lt t1 t2]
  in (errs, TBool)

equOp :: Maybe Type -> Maybe Type -> ([TypeError], Type)
equOp mt1 mt2 =
  let t1 = maybe TInt id mt1
      t2 = maybe TInt id mt2
      errs = if t1 == t2 then [] else [BinOpWrongType Equ t1 t2]
  in (errs, TBool)

checkUnOp :: UOp -> Maybe Type -> ([TypeError], Type)
checkUnOp Minus mt =
  let t = maybe TInt id mt
      errs = if t == TInt then [] else [UnOpWrongType Minus t]
  in (errs, TInt)
checkUnOp Not mt =
  let t = maybe TBool id mt
      errs = if t == TBool then [] else [UnOpWrongType Not t]
  in (errs, TBool)

checkProgTypes :: Prog -> [TypeError]
checkProgTypes prog =
  let funs = map (\(Fun name _ _ _) -> (name, TList)) prog
  in concatMap (checkFunTypes funs) prog

checkFunTypes :: TypeEnv -> Fun -> [TypeError]
checkFunTypes funs (Fun name param stmts retExpr) =
  let vars = [(param, TList)]
      (stmtErrs, vars') = checkStmtsTypes funs vars stmts
      (retErrs, retT)   = inferExp funs vars' retExpr
      retTypeErrs = case retT of
        Just TList -> []
        Just t     -> [WrongReturnType name t]
        Nothing    -> []
  in stmtErrs ++ retErrs ++ retTypeErrs

checkStmtsTypes :: TypeEnv -> TypeEnv -> Stmts -> ([TypeError], TypeEnv)
checkStmtsTypes funs vars [] = ([], vars)
checkStmtsTypes funs vars (s:ss) =
  let (errs1, vars') = checkStmtTypes funs vars s
      (errs2, vars'') = checkStmtsTypes funs vars' ss
  in (errs1 ++ errs2, vars'')

checkStmtTypes :: TypeEnv -> TypeEnv -> Stmt -> ([TypeError], TypeEnv)
checkStmtTypes funs vars (Assign x e) =
  let (errs, t) = inferExp funs vars e
      (assignErrs, vars') = case (lookup x vars, t) of
        (Nothing, Just t')  -> ([], (x, t') : vars)
        (Nothing, Nothing)  -> ([], vars)
        (Just t0, Just t')  ->
          if t0 == t' then ([], vars) else ([AssignTypeMismatch x t0 t'], vars)
        (Just _, Nothing)   -> ([], vars)
  in (errs ++ assignErrs, vars')

checkStmtTypes funs vars (While cond body) =
  let (condErrs, condT) = inferExp funs vars cond
      condBoolErrs = case condT of
        Just TBool -> []
        Just t     -> [CondNotBool t]
        Nothing    -> []
      (bodyErrs, _) = checkStmtsTypes funs vars body
  in (condErrs ++ condBoolErrs ++ bodyErrs, vars)

checkStmtTypes funs vars (If cond thn els) =
  let (condErrs, condT) = inferExp funs vars cond
      condBoolErrs = case condT of
        Just TBool -> []
        Just t     -> [CondNotBool t]
        Nothing    -> []
      (thnErrs, _) = checkStmtsTypes funs vars thn
      (elsErrs, _) = checkStmtsTypes funs vars els
  in (condErrs ++ condBoolErrs ++ thnErrs ++ elsErrs, vars)

checkStmtTypes funs vars (Case expr clauses) =
  let (exprErrs, exprT) = inferExp funs vars expr
      clauseErrs = concatMap (checkClauseTypes funs vars exprT) clauses
  in (exprErrs ++ clauseErrs, vars)

checkClauseTypes :: TypeEnv -> TypeEnv -> Maybe Type -> Clause -> [TypeError]
checkClauseTypes funs vars exprT (Clause pat body) =
  let (patErrs, patT, patVars) = inferPat exprT pat
      mismatchErrs = case (exprT, patT) of
        (Just et, Just pt) -> if et == pt then [] else [PatMismatch et pt]
        _                  -> []
      vars' = patVars ++ vars
      (bodyErrs, _) = checkStmtsTypes funs vars' body
  in patErrs ++ mismatchErrs ++ bodyErrs

-- Returns (errors, type of pattern, new variables introduced)
-- ctx is the expected type from the case expression
-- IMPORTANT: PCons patterns do NOT generate ConsExpType errors.
-- Sub-pattern type errors are reported as PatMismatch at the clause level.
-- The type of PCons is always TList regardless of sub-pattern types.
inferPat :: Maybe Type -> Pattern -> ([TypeError], Maybe Type, TypeEnv)
inferPat _   PNil      = ([], Just TList, [])
inferPat _   (PLitN _) = ([], Just TInt, [])
inferPat _   (PLitB _) = ([], Just TBool, [])
inferPat ctx (PVar x)  =
  let t = case ctx of { Just t' -> t'; Nothing -> TList }
  in ([], Nothing, [(x, t)])
inferPat _ (PCons p1 p2) =
  -- Sub-patterns: p1 binds as int, p2 binds as list
  -- We do NOT report ConsExpType here; type errors in sub-patterns
  -- are handled by their own PatMismatch if needed at a higher level.
  -- We just collect any variable bindings.
  let (errs1, _, vars1) = inferPat (Just TInt)  p1
      (errs2, _, vars2) = inferPat (Just TList) p2
  in (errs1 ++ errs2, Just TList, vars1 ++ vars2)
