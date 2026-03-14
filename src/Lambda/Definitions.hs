module Lambda.Definitions where

import qualified Data.Set as Set
import Parser.Definitions

type AnnProgram a b = [AnnSupercomb a b]

type AnnSupercomb a b = (Name, [a], AnnExpr a b)

type AnnExpr a b = (b, AnnExpr' a b)
data AnnExpr' a b
  = AInt Int
  | AConstr ConsTag Int
  | AVar Name
  | APrim Name [AnnExpr a b]
  | AApp (AnnExpr a b) (AnnExpr a b)
  | ALet [AnnDefn a b] (AnnExpr a b)
  | ACase (AnnExpr a b) [AnnAlt a b]
  | ALambda [a] (AnnExpr a b)
  deriving (Show, Eq)

type AnnDefn a b = (a, AnnExpr a b)

type AnnAlt a b = (ConsTag, [a], AnnExpr a b)

type FreeVars = Set.Set Name
