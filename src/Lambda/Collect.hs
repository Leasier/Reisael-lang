module Lambda.Collect (collectSCs) where

import Data.List (partition)
import Parser.Definitions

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
    (lambdas, nonLambdas) = partition isLambda defns
    scsLambdas = concatMap collectSC_DefLambda lambdas
    (scsNonLambdas, defns') = sumUp collectSC_DefnNonLambda nonLambdas

isLambda :: CoreDefn -> Bool
isLambda (_, ELambda _ _) = True
isLambda _ = False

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
