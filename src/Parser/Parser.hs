{-# LANGUAGE LambdaCase #-}

module Parser.Parser (rparser, expr) where

import Control.Applicative (Alternative (many, some, empty, (<|>)))
import Parser.Definitions (
  BinOp (..), Token (..), Parser (..), Expr (..), CoreExpr, CoreDefn, CoreAlt, CoreSupercomb, Name, ConsTag, CoreProgram,
  app, eof, hditem, exactly, toName, unwrap
  )

int :: Parser [Token] Int
int = P $ \case
  (Num n : xs) -> Just (n, xs)
  _            -> Nothing

nat :: Parser [Token] Int
nat = P $ \case
  (Num n : xs) ->
    if n >= 0
      then Just (n, xs)
      else Nothing
  _            -> Nothing

var :: Parser [Token] Name
var = P $ \case
  (Ident s : xs) -> Just (s, xs)
  _              -> Nothing

aexpr :: Parser [Token] CoreExpr
aexpr =
  do
    n <- int
    return (EInt n)
  <|>
  do
    exactly Pack
    exactly LBrace
    t <- consid
    exactly Comma
    a <- nat
    exactly RBrace
    return (EConstr t a)
  <|>
  do
    v <- var
    return (EVar v)
  <|>
  do
    exactly LParen
    e <- expr
    exactly RParen
    return e

expr :: Parser [Token] CoreExpr
expr =
  do
    exactly Let
    d <- defn
    ds <- many $ do
      exactly SCol
      d' <- defn
      return d'
    exactly In
    e <- expr
    return (ELet (d : ds) e)
  <|>
  do
    exactly Case
    e <- expr
    exactly Of
    as <- some alt
    exactly End
    return (ECase e as)
  <|>
  do
    exactly BSlash
    vs <- some var
    exactly Dot
    e <- expr
    return (ELambda vs e)
  <|>
  expr1

consid :: Parser [Token] ConsTag
consid = int

expr1 :: Parser [Token] CoreExpr
expr1 =
  do
    e1 <- expr2
    exactly (BinOp OR)
    e2 <- expr1
    return (EApp (EApp (EVar "or") e1) e2)
  <|>
  expr2

expr2 :: Parser [Token] CoreExpr
expr2 =
  do
    e1 <- expr3
    exactly (BinOp AND)
    e2 <- expr2
    return (EApp (EApp (EVar "and") e1) e2)
  <|>
  expr3

range :: [BinOp] -> Parser [Token] String
range = foldl (<|>) empty . map (\op ->
    do
      tok <- hditem
      if tok == BinOp op
        then return (toName op)
        else empty
  )

expr3 :: Parser [Token] CoreExpr
expr3 =
  do
    e1 <- expr4
    op <- range [ILT, ILE, IGT, IGE, IEQ, NEQ]
    e2 <- expr4
    return (EPrim op [e1, e2])
  <|>
  expr4

expr4 :: Parser [Token] CoreExpr
expr4 = do
  e <- expr5
  es <- many $ do
    op <- range [ADD, SUB]
    e' <- expr5
    return (op, e')
  return (foldl (\e1 (op, e2) -> EPrim op [e1, e2]) e es)

expr5 :: Parser [Token] CoreExpr
expr5 = do
  e <- expr6
  es <- many $ do
    op <- range [MUL, DIV, MOD]
    e' <- expr6
    return (op, e')
  return (foldl (\e1 (op, e2) -> EPrim op [e1, e2]) e es)

expr6 :: Parser [Token] CoreExpr
expr6 =
  do
    exactly NOT
    e <- expr6
    return (EApp (EVar "not") e)
  <|>
  expr7

expr7 :: Parser [Token] CoreExpr
expr7 = do
  f <- aexpr
  args <- many aexpr
  return (foldl EApp f args)

defn :: Parser [Token] CoreDefn
defn = do
  v <- var
  exactly Assign
  e <- expr
  return (v, e)

alt :: Parser [Token] CoreAlt
alt = do
  exactly Each
  exactly LBrace
  cid <- consid
  exactly RBrace
  vs <- many var
  exactly RArrow
  e <- expr
  return (cid, vs, e)

supercomb :: Parser [Token] CoreSupercomb
supercomb = do
  v <- var
  vs <- many var
  exactly Assign
  e <- expr
  exactly SCol
  return (v, vs, e)

program :: Parser [Token] CoreProgram
program = do
  prog <- many supercomb
  eof
  return prog

rparser :: [Token] -> Maybe CoreProgram
rparser = unwrap . app program
