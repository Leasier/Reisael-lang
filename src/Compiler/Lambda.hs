module Compiler.Lambda (lambdaLift, freeVars, freeVarsOfDefn) where

import Data.List (partition)
import qualified Data.Set as Set
import Parser.Definitions
import Compiler.Definitions
import Utils.Assoc
import Utils.Rename

lambdaLift :: CoreProgram -> CoreProgram
lambdaLift = collectSCs . renameLambda "$" . abstractJ . freeVars . abstractCase . renameLambda "$$"

renameLambda :: String -> CoreProgram -> CoreProgram
renameLambda prefix = rename prefix gen

gen :: Updater Name
gen name name' = ((name, name'), name')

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
    (aLambdas, aNonLambdas) = partition isALambda aDefns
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

isALambda :: AnnDefn Name FreeVars -> Bool
isALambda (_, (_, ALambda _ _)) = True
isALambda _ = False

extFreeVars :: Assoc Name [Name] -> FreeVars -> FreeVars
extFreeVars mp fv = Set.unions [Set.fromList (assFind mp name [name]) | name <- Set.toList fv]

collectSCs :: CoreProgram -> CoreProgram
collectSCs prog = extra ++ prog'
  where
    (extra, prog') = sumUp collectSC_Supercomb prog

sumUp :: (a -> ([b], c)) -> [a] -> ([b], [c])
sumUp f s = (concat p, q)
  where
    (p, q) = unzip $ map f s

collectSC_Supercomb :: CoreSupercomb -> ([CoreSupercomb], CoreSupercomb)
collectSC_Supercomb (name, args, body) = case extract args body of
    Nothing -> (scs, (name, args, body'))
    Just (argsLambda, (scsLambda, eLambda)) -> (scsLambda, (name, argsLambda, eLambda))
  where
    extract [] (ELet [(name1, ELambda argsLambda eLambda)] (EVar name2))
      | name1 == name2 = Just (argsLambda, collectSC_Expr eLambda)
    extract _ _ = Nothing
    (scs, body') = collectSC_Expr body

collectSC_Expr :: CoreExpr -> ([CoreSupercomb], CoreExpr)
collectSC_Expr (EInt n) = ([], EInt n)
collectSC_Expr (EConstr t n) = ([], EConstr t n)
collectSC_Expr (EVar name) = ([], EVar name)
collectSC_Expr (EPrim name es) = (scss, EPrim name es')
  where
    (scss, es') = sumUp collectSC_Expr es
collectSC_Expr (EApp e1 e2) = (scs1 ++ scs2, EApp e1' e2')
  where
    (scs1, e1') = collectSC_Expr e1
    (scs2, e2') = collectSC_Expr e2
collectSC_Expr (ELet defns e) = (scsDefns ++ scsE, if (null defns') then e' else ELet defns' e')
  where
    (scsDefns, defns') = collectSC_Defns defns
    (scsE, e') = collectSC_Expr e
collectSC_Expr (ECase e alts) = (scsE ++ scsAlts, ECase e' alts')
  where
    (scsE, e') = collectSC_Expr e
    (scsAlts, alts') = collectSC_Alts alts
collectSC_Expr (ELambda args body) = (scs, ELambda args body')
  where
    (scs, body') = collectSC_Expr body

collectSC_Defns :: [CoreDefn] -> ([CoreSupercomb], [CoreDefn])
collectSC_Defns defns = (scsLambdas ++ scsNonLambdas, defns')
  where
    (lambdas, nonLambdas) = partition isELambda defns
    scsLambdas = concatMap collectSC_DefLambda lambdas
    (scsNonLambdas, defns') = sumUp collectSC_DefnNonLambda nonLambdas

isELambda :: CoreDefn -> Bool
isELambda (_, ELambda _ _) = True
isELambda _ = False

collectSC_DefLambda :: CoreDefn -> [CoreSupercomb]
collectSC_DefLambda (name, ELambda args body) = (name, args, body') : scs
  where
    (scs, body') = collectSC_Expr body
collectSC_DefLambda _ = error "This cannot happen in `collectSC_DefLambda`!"

collectSC_DefnNonLambda :: CoreDefn -> ([CoreSupercomb], CoreDefn)
collectSC_DefnNonLambda (name, e) = (scs, (name, e'))
  where
    (scs, e') = collectSC_Expr e

collectSC_Alts :: [CoreAlt] -> ([CoreSupercomb], [CoreAlt])
collectSC_Alts = sumUp collectSC_Alt

collectSC_Alt :: CoreAlt -> ([CoreSupercomb], CoreAlt)
collectSC_Alt (t, name, e) = (scs, (t, name, e'))
  where
    (scs, e') = collectSC_Expr e
