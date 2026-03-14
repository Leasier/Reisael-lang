{-# LANGUAGE LambdaCase #-}

module Parser.Lexer (rlex) where

import Control.Applicative (Alternative ((<|>), some, many))
import Data.Char (isDigit, isAlpha, isSpace)
import Parser.Definitions (
  BinOp (..), Parser (P), Token (..),
  app, eof, exactly, sat, unwrap,
  )

space :: Parser String Char
space = sat isSpace

symbol :: Parser String Token
symbol = P $ \case
    ('<' : xs)       -> case xs of
      ('=' : xss) -> Just (BinOp ILE, xss)
      _           -> Just (BinOp ILT, xs)
    ('>' : xs)       -> case xs of
      ('=' : xss) -> Just (BinOp IGE, xss)
      _           -> Just (BinOp IGT, xs)
    ('=' : xs)       -> case xs of
      ('=' : xss) -> Just (BinOp IEQ, xss)
      _           -> Just (Assign, xs)
    ('!' : '=' : xs) -> Just (BinOp NEQ, xs)
    ('&' : '&' : xs) -> Just (BinOp AND, xs)
    ('|' : xs)       -> case xs of
      ('|' : xss) -> Just (BinOp OR, xss)
      _           -> Just (Each, xs)
    ('-' : '>' : xs) -> Just (RArrow, xs)
    ('+' : xs)       -> Just (BinOp ADD, xs)
    ('-' : xs)       -> Just (BinOp SUB, xs)
    ('*' : xs)       -> Just (BinOp MUL, xs)
    ('/' : xs)       -> Just (BinOp DIV, xs)
    ('%' : xs)       -> Just (BinOp MOD, xs)
    ('\\' : xs)      -> Just (BSlash, xs)
    ('.' : xs)       -> Just (Dot, xs)
    ('(' : xs)       -> Just (LParen, xs)
    (')' : xs)       -> Just (RParen, xs)
    ('{' : xs)       -> Just (LBrace, xs)
    (',' : xs)       -> Just (Comma, xs)
    ('}' : xs)       -> Just (RBrace, xs)
    (';' : xs)       -> Just (SCol, xs)
    ('~' : xs)       -> Just (NOT, xs)
    _                -> Nothing

digit :: Parser String Char
digit = sat isDigit

nat :: Parser String Int
nat = do
  s <- some digit
  return (read s)

int' :: Parser String Int
int' =
  nat
  <|>
  do
    exactly '-'
    n <- nat
    return (-n)

int :: Parser String Token
int = do
  n <- int'
  return (Num n)

alpha :: Parser String Char
alpha = sat isAlpha

ident :: Parser String Token
ident = do
  x <- alpha
  xs <- many (alpha <|> digit)
  let s = x : xs
  case s of
    "let"  -> return Let
    "in"   -> return In
    "case" -> return Case
    "of"   -> return Of
    "end"  -> return End
    "Pack" -> return Pack
    _      -> return (Ident s)

item :: Parser String Token
item =
  symbol
  <|>
  int
  <|>
  ident

lexer :: Parser String [Token]
lexer =
  eof
  <|>
  do
    space
    xs <- lexer
    return xs
  <|>
  do
    x  <- item
    xs <- lexer
    return (x : xs)

rlex :: String -> Maybe [Token]
rlex = unwrap . app lexer
