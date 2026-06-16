{- TAREA DE PROGRAMACIÓN FUNCIONAL 2026 -}
{- PRETTY-PRINTING -}
module PP where

import AST
import Data.List (intercalate)

-- Pretty-printing de un programa.
-- Funciones separadas por línea en blanco; una sola newline al final.
ppProg :: Prog -> String
ppProg [] = ""
ppProg funs = intercalate "\n\n" (map ppFun funs) ++ "\n"

ppFun :: Fun -> String
ppFun (Fun name param stmts expr) =
  "fun " ++ name ++ " " ++ param ++ " " ++ ppStmts 0 stmts
  ++ " " ++ ppExp expr ++ ";"

ppStmts :: Int -> Stmts -> String
ppStmts ind stmts =
  "{\n"
  ++ concatMap (\s -> indent (ind+1) ++ ppStmt (ind+1) s ++ ";\n") stmts
  ++ indent ind ++ "}"

ppStmt :: Int -> Stmt -> String
ppStmt _   (Assign x e)        = x ++ " := " ++ ppExp e
ppStmt ind (While cond body)   = "while " ++ ppExp cond ++ " " ++ ppStmts ind body
ppStmt ind (If cond thn els)   =
  "if " ++ ppExp cond ++ " then " ++ ppStmts ind thn ++ " else " ++ ppStmts ind els
ppStmt ind (Case expr clauses) = "case " ++ ppExp expr ++ " of " ++ ppClauses ind clauses

ppClauses :: Int -> [Clause] -> String
ppClauses ind clauses =
  "{\n"
  ++ concatMap (\c -> indent (ind+1) ++ ppClause (ind+1) c ++ ";\n") clauses
  ++ indent ind ++ "}"

ppClause :: Int -> Clause -> String
ppClause ind (Clause pat stmts) = ppPat pat ++ " -> " ++ ppStmts ind stmts

ppPat :: Pattern -> String
ppPat PNil          = "Nil"
ppPat (PCons p1 p2) = "(Cons " ++ ppPat p1 ++ " " ++ ppPat p2 ++ ")"
ppPat (PLitN n)     = show n
ppPat (PLitB b)     = show b
ppPat (PVar x)      = x

ppExp :: Exp -> String
ppExp (LitN n)         = show n
ppExp (LitB b)         = show b
ppExp Nil              = "Nil"
ppExp (Var x)          = x
ppExp (Cons e1 e2)     = "(Cons " ++ ppExp e1 ++ " " ++ ppExp e2 ++ ")"
ppExp (Head e)         = "(head " ++ ppExp e ++ ")"
ppExp (Tail e)         = "(tail " ++ ppExp e ++ ")"
ppExp (Call f e)       = "(" ++ f ++ " " ++ ppExp e ++ ")"
ppExp (BinOp op e1 e2) = "(" ++ ppExp e1 ++ " " ++ ppBOp op ++ " " ++ ppExp e2 ++ ")"
ppExp (UnOp op e)      = "(" ++ ppUOp op ++ ppExp e ++ ")"

ppBOp :: BOp -> String
ppBOp Add = "+"; ppBOp Sub = "-"; ppBOp Times = "*"; ppBOp Div = "/"
ppBOp Mod = "%"; ppBOp And = "&&"; ppBOp Or = "||"; ppBOp Equ = "=="; ppBOp Lt = "<"

ppUOp :: UOp -> String
ppUOp Minus = "-"
ppUOp Not   = "!"

indent :: Int -> String
indent n = replicate (n * 4) ' '
