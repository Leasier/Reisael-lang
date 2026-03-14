{-# LANGUAGE LambdaCase #-}

module Parser.Definitions where

import Control.Applicative (Alternative (empty, (<|>)))
import Data.List (intercalate)

data BinOp
  = ADD | SUB | MUL | DIV | MOD
  | ILT | ILE | IGT | IGE | IEQ | NEQ
  | AND | OR
  deriving (Show, Eq)

data Token
  = Assign
  | Let | In
  | Case | Of | Each | End
  | BSlash | Dot
  | LParen | RParen
  | Pack | LBrace | Comma | RBrace
  | RArrow
  | SCol
  | NOT
  | BinOp BinOp
  | Num Int
  | Ident String
  deriving (Show, Eq)

newtype Parser s t = P (s -> Maybe (t, s))

app :: Parser s t -> s -> Maybe (t, s)
app (P f) = f

instance Functor (Parser s) where
  fmap f p = P $ \program ->
    case app p program of 
      Nothing -> Nothing
      Just (x, r) -> Just (f x, r)

instance Applicative (Parser s) where
  pure x = P $ \program ->
    Just (x, program)

  g <*> f = P $ \program ->
    case app g program of
      Nothing -> Nothing
      Just (h, r) -> app (h <$> f) r

instance Monad (Parser s) where
  p >>= f = P $ \program ->
    case app p program of
      Nothing -> Nothing
      Just (x, r) -> app (f x) r

instance Alternative (Parser s) where
  empty = P $ const Nothing

  p <|> q = P $ \program ->
    case app p program of
      Nothing -> app q program
      oth -> oth

type Name = String

type Program a = [Supercomb a]
type CoreProgram = Program Name

type Supercomb a = (Name, [a], Expr a)
type CoreSupercomb = Supercomb Name

data Expr a
  = EInt Int
  | EConstr ConsTag Int
  | EVar Name
  | EPrim Name [Expr a]
  | EApp (Expr a) (Expr a)
  | ELet [Defn a] (Expr a)
  | ECase (Expr a) [Alt a]
  | ELambda [a] (Expr a)
  deriving Eq
type CoreExpr = Expr Name

type Defn a = (a, Expr a)
type CoreDefn = Defn Name

type Alt a = (ConsTag, [a], Expr a)
type CoreAlt = Alt Name

type ConsTag = Int

showConstr :: ConsTag -> Int -> Name
showConstr t n = "Pack {" ++ show t ++ "," ++ show n ++ "}"

instance Show a => Show (Expr a) where
  show e = show' e ++ "\n"

show' :: Show a => Expr a -> String
show' (EInt n) = show n
show' (EConstr t n) = "Pack {" ++ show t ++ ", " ++ show n ++ "}"
show' (EVar name) = name
show' (EPrim name es) = "(" ++ name ++ ") " ++ unwords (map discrShow es)
show' (EApp e1 e2) = show' e1 ++ " " ++ discrShow e2
show' (ELet defns e) = "let " ++ intercalate "; " (map showDefn defns) ++ "\nin " ++ show' e
  where
    showDefn (binder, e) = show binder ++ " = " ++ show' e
show' (ECase e alts) = "case " ++ show' e ++ " of\n" ++ intercalate "\n" (map showAlt alts)
  where
    showAlt (t, binders, e) = "| {" ++ show t ++ "} " ++ unwords (map show binders) ++ " -> " ++ show' e
show' (ELambda args body) = "\\ " ++ unwords (map show args) ++ " . " ++ show' body

discrShow :: Show a => Expr a -> String
discrShow e
    | needParen e = "(" ++ show' e ++ ")"
    | otherwise   = show' e
  where
    needParen (EInt _) = False
    needParen (EConstr _ _) = False
    needParen (EVar _) = False
    needParen _ = True

eof :: Parser [a] [b]
eof = P $ \case
  [] -> Just ([], [])
  _  -> Nothing

hditem :: Parser [a] a
hditem = P $ \case
  [] -> Nothing
  (x : xs) -> Just (x, xs)

sat :: (a -> Bool) -> Parser [a] a
sat p = do
  x <- hditem
  if p x
    then return x
    else empty

exactly :: Eq a => a -> Parser [a] ()
exactly x = do
  sat (== x)
  return ()

toName :: BinOp -> Name
toName = \case
  ADD -> "+"
  SUB -> "-"
  MUL -> "*"
  DIV -> "/"
  MOD -> "%"
  ILT -> "<"
  ILE -> "<="
  IGT -> ">"
  IGE -> ">="
  IEQ -> "=="
  NEQ -> "!="
  AND -> "&&"
  OR  -> "||"

unwrap :: Maybe (a, b) -> Maybe a
unwrap mpr = case mpr of
  Nothing     -> Nothing
  Just (x, _) -> Just x
