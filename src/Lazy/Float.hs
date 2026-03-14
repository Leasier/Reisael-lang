module Lazy.Float (float) where

import Data.List (partition)
import Parser.Definitions
import Lazy.Definitions
import Lazy.MFE

type FloatedDefn = (Level, [CoreDefn])

float :: Program (Name, Level) -> CoreProgram
float = concatMap floatSC

floatSC :: Supercomb (Name, Level) -> [CoreSupercomb]
floatSC (name, [], body) = (name, [], body') : map (\(namei, e) -> (namei, [], e)) flatDefns
  where
    (defns, body') = floatExpr body
    flatDefns = concatMap snd defns
floatSC _ = error "This cannot happen in `floatSC`!"

floatExpr :: Expr (Name, Level) -> ([FloatedDefn], CoreExpr)
floatExpr (EInt n) = ([], EInt n)
floatExpr (EConstr t n) = ([], EConstr t n)
floatExpr (EVar name) = ([], EVar name)
floatExpr (EPrim name es) = (concat fds, EPrim name es')
  where
    (fds, es') = unzip $ map floatExpr es
floatExpr (EApp e1 e2) = (fd1 ++ fd2, EApp e1' e2')
  where
    (fd1, e1') = floatExpr e1
    (fd2, e2') = floatExpr e2
floatExpr (ELet [] e) = floatExpr e
floatExpr (ELet defns e) = (concat fds ++ [(levelOfBinder $ head binders, defns')] ++ fd, e')
  where
    (binders, es) = unzip defns
    (fds, es') = unzip $ map floatExpr es
    names = map nameOfBinder binders
    defns' = zip names es'
    (fd, e') = floatExpr e
floatExpr (ECase e alts) = (fd ++ concat fdAlts, ECase e' alts')
  where
    (fd, e') = floatExpr e
    (fdAlts, alts') = unzip $ map floatAlt alts
floatExpr (ELambda binders body) = (fdOuter, makeLambda names $ install fdThis body')
  where
    (fd, body') = floatExpr body
    lv = levelOfBinder $ head binders
    (fdThis, fdOuter) = partition ((>= lv) . fst) fd
    names = map nameOfBinder binders

nameOfBinder :: (Name, Level) -> Name
nameOfBinder = fst

floatAlt :: Alt (Name, Level) -> ([FloatedDefn], CoreAlt)
floatAlt (t, [], e) = (fd, (t, [], e'))
  where
    (fd, e') = floatExpr e
floatAlt (t, binders, e) = (fdOuter, (t, names, install fdThis e'))
  where
    (fd, e') = floatExpr e
    lv = levelOfBinder $ head binders
    (fdThis, fdOuter) = partition ((>= lv) . fst) fd
    names = map nameOfBinder binders

install :: [FloatedDefn] -> CoreExpr -> CoreExpr
install [] e = e
install defns e = ELet (concatMap snd defns) e

makeLambda :: [Name] -> CoreExpr -> CoreExpr
makeLambda args (ELambda args' body) = ELambda (args ++ args') body
makeLambda args body = ELambda args body
