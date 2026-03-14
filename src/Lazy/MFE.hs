module Lazy.MFE (identifyMFEs, levelOfBinder) where

import Parser.Definitions
import Lambda.Definitions
import Lazy.Definitions

identifyMFEs :: AnnProgram (Name, Level) Level -> Program (Name, Level)
identifyMFEs aProg = [(name, [], identifyMFEs_Expr 0 aBody) | (name, [], aBody) <- aProg]

identifyMFEs_Expr :: Level -> AnnExpr (Name, Level) Level -> Expr (Name, Level)
identifyMFEs_Expr globalLev (localLev, ae)
    | notMFECandidate ae || globalLev == localLev = e
    | otherwise                              = ELet [(("$mfe", localLev), e)] (EVar "$mfe")
  where
    e = identifyMFEs_Expr' globalLev ae

notMFECandidate :: AnnExpr' (Name, Level) Level -> Bool
notMFECandidate (AInt _) = True
notMFECandidate (AConstr _ _) = True
notMFECandidate (AVar _) = True
notMFECandidate (ALambda _ _) = True
notMFECandidate _ = False

identifyMFEs_Expr' :: Level -> AnnExpr' (Name, Level) Level -> Expr (Name, Level)
identifyMFEs_Expr' lev (AInt n) = EInt n
identifyMFEs_Expr' lev (AConstr t n) = EConstr t n
identifyMFEs_Expr' lev (AVar name) = EVar name
identifyMFEs_Expr' lev (APrim name aes) = EPrim name es
  where
    es = map (identifyMFEs_Expr lev) aes
identifyMFEs_Expr' lev (AApp ae1 ae2) = EApp e1 e2
  where
    e1 = identifyMFEs_Expr lev ae1
    e2 = identifyMFEs_Expr lev ae2
identifyMFEs_Expr' lev (ALet aDefns ae) = ELet defns e
  where
    defns = [((name, levi), identifyMFEs_Expr lev aei) | ((name, levi), aei) <- aDefns]
    e = identifyMFEs_Expr lev ae
identifyMFEs_Expr' lev (ACase ae aAlts) = ECase e alts
  where
    e = identifyMFEs_Expr lev ae
    alts = map (identifyMFEs_Alt lev) aAlts
identifyMFEs_Expr' lev (ALambda args aBody) = ELambda args body
  where
    body = identifyMFEs_Expr (levelOfBinder $ head args) aBody

identifyMFEs_Alt :: Level -> AnnAlt (Name, Level) Level -> Alt (Name, Level)
identifyMFEs_Alt lv (t, [], e) = (t, [], identifyMFEs_Expr lv e)
identifyMFEs_Alt lv (t, binders, e) = (t, binders, identifyMFEs_Expr lvAlt e)
  where
    lvAlt = levelOfBinder $ head binders

levelOfBinder :: (Name, Level) -> Level
levelOfBinder = snd
