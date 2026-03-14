module Lambda.Abstract (abstractCase, abstractJ) where

import Data.List (partition)
import qualified Data.Set as Set
import Utils.Assoc
import Parser.Definitions
import Lambda.Definitions

abstractCase :: CoreProgram -> CoreProgram
abstractCase prog = [(name, args, abstractCase_Expr True e) | (name, args, e) <- prog]

abstractCase_Expr :: Bool -> CoreExpr -> CoreExpr
abstractCase_Expr stri (EInt n) = EInt n
abstractCase_Expr stri (EConstr t n) = EConstr t n
abstractCase_Expr stri (EVar name) = EVar name
abstractCase_Expr stri (EPrim name es) = EPrim name es'
  where
    es' = map (abstractCase_Expr stri) es
abstractCase_Expr stri (EApp e1 e2) = EApp e1' e2'
  where
    e1' = abstractCase_Expr False e1; e2' = abstractCase_Expr False e2
abstractCase_Expr stri (ELet defns e) = ELet defns' e'
  where
    defns' = [(name, abstractCase_Expr False aei) | (name, aei) <- defns]
    e' = abstractCase_Expr stri e
abstractCase_Expr True (ECase e alts) = ECase e' alts'
  where
    e' = abstractCase_Expr True e
    alts' = [(t, binders, abstractCase_Expr True aei) | (t, binders, aei) <- alts]
abstractCase_Expr False (ECase ae aAlts) = ELet [("$$sc", sc)] (EVar "$$sc")
  where
    sc = ELambda [] $ abstractCase_Expr True (ECase ae aAlts)
abstractCase_Expr stri (ELambda args e) = ELambda args e'
  where
    e' = abstractCase_Expr True e

abstractJ :: AnnProgram Name FreeVars -> CoreProgram
abstractJ aProg = [(name, args, abstractJ_Expr [] ae) | (name, args, ae) <- aProg]

abstractJ_Expr :: Assoc Name [Name] -> AnnExpr Name FreeVars -> CoreExpr
abstractJ_Expr mp (fv, AInt n) = EInt n
abstractJ_Expr mp (fv, AConstr t n) = EConstr t n
abstractJ_Expr mp (fv, AVar name) = foldl EApp (EVar name) $ map EVar (assFind mp name [])
abstractJ_Expr mp (fv, APrim name aes) = EPrim name es
  where
    es = map (abstractJ_Expr mp) aes
abstractJ_Expr mp (fv, AApp ae1 ae2) = EApp e1 e2
  where
    e1 = abstractJ_Expr mp ae1; e2 = abstractJ_Expr mp ae2
abstractJ_Expr mp (_, ALet aDefns ae) = ELet (lambdas ++ nonLambdas) e
  where
    nameSet = Set.fromList $ map fst aDefns
    (aLambdas, aNonLambdas) = partition isLambda aDefns
    lambdaNames = map fst aLambdas
    lambdaNameSet = Set.fromList lambdaNames
    fv = Set.difference (Set.unions [fvi | (_, (fvi, _)) <- aLambdas]) lambdaNameSet
    extNames = Set.toList $ extFreeVars mp fv
    mp' = [(name, extNames) | name <- lambdaNames] ++ mp
    lambdas = [(name, ELambda (extNames ++ args) $ abstractJ_Expr mp' aei) | (name, (_, ALambda args aei)) <- aLambdas]
    nonLambdas = [(name, abstractJ_Expr mp' aei) | (name, aei) <- aNonLambdas]
    e = abstractJ_Expr mp' ae
abstractJ_Expr mp (fv, ACase ae aAlts) = ECase e alts
  where
    e = abstractJ_Expr mp ae
    alts = [(t, binders, abstractJ_Expr mp aei) | (t, binders, aei) <- aAlts]
abstractJ_Expr mp (fv, ALambda args ae) = ELet [("$sc", sc)] e
  where
    fvList = Set.toList $ Set.union fv $ extFreeVars mp fv
    sc = ELambda (fvList ++ args) $ abstractJ_Expr mp ae
    e = foldl EApp (EVar "$sc") (map EVar fvList)

isLambda :: AnnDefn Name FreeVars -> Bool
isLambda (_, (_, ALambda _ _)) = True
isLambda _ = False

extFreeVars :: Assoc Name [Name] -> FreeVars -> FreeVars
extFreeVars mp fv = Set.unions [Set.fromList (assFind mp name [name]) | name <- Set.toList fv]
