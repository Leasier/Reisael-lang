module Lambda.FreeVars (freeVars, freeVarsOfDefn) where

import qualified Data.Set as Set
import Parser.Definitions
import Lambda.Definitions

freeVars :: CoreProgram -> AnnProgram Name FreeVars
freeVars prog = [(name, args, freeVarsExpr (Set.fromList args) body) | (name, args, body) <- prog]

freeVarsExpr :: FreeVars -> CoreExpr -> AnnExpr Name FreeVars
freeVarsExpr cand (EInt n) = (Set.empty, AInt n)
freeVarsExpr cand (EConstr t n) = (Set.empty, AConstr t n)
freeVarsExpr cand (EVar name)
  | Set.member name cand = (Set.singleton name, AVar name)
  | otherwise            = (Set.empty, AVar name)
freeVarsExpr cand (EPrim name es) = (Set.unions fvs, APrim name aes)
  where
    aes = map (freeVarsExpr cand) es
    fvs = map freeVarsOfExpr aes
freeVarsExpr cand (EApp e1 e2) = (Set.union fv1 fv2, AApp ae1 ae2)
  where
    ae1 = freeVarsExpr cand e1; ae2 = freeVarsExpr cand e2
    fv1 = freeVarsOfExpr ae1; fv2 = freeVarsOfExpr ae2
freeVarsExpr cand (ELet defns e) = (Set.difference (Set.union (Set.unions fvDefns) fv) names, ALet aDefns ae)
  where
    names = Set.fromList $ map fst defns
    cand' = Set.union cand names
    aDefns = [(name, freeVarsExpr cand' ei) | (name, ei) <- defns]
    fvDefns = map freeVarsOfDefn aDefns
    ae = freeVarsExpr cand' e
    fv = freeVarsOfExpr ae
freeVarsExpr cand (ECase e alts) = (Set.difference (Set.union fv (Set.unions fvAlts)) binderSet, ACase ae aAlts)
  where
    ae = freeVarsExpr cand e
    fv = freeVarsOfExpr ae
    binderSet = Set.unions [Set.fromList binders | (_, binders, _) <- alts]
    aAlts = [(t, binders, freeVarsExpr (Set.union cand $ Set.fromList binders) ei) | (t, binders, ei) <- alts]
    fvAlts = map freeVarsOfAlt aAlts
freeVarsExpr cand (ELambda args body) = (Set.difference fv args', ALambda args aBody)
  where
    args' = Set.fromList args
    cand' = Set.union cand args'
    aBody = freeVarsExpr cand' body
    fv = freeVarsOfExpr aBody

freeVarsOfExpr :: AnnExpr Name FreeVars -> FreeVars
freeVarsOfExpr = fst

freeVarsOfDefn :: AnnDefn Name FreeVars -> FreeVars
freeVarsOfDefn = freeVarsOfExpr . snd

freeVarsOfAlt :: AnnAlt Name FreeVars -> FreeVars
freeVarsOfAlt (_, _, ae) = freeVarsOfExpr ae
