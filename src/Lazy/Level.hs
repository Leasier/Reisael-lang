module Lazy.Level (markLevels) where

import qualified Data.Set as Set
import Utils.Assoc
import Parser.Definitions
import Lambda.Definitions
import Lambda.FreeVars
import Lazy.Definitions

markLevels :: CoreProgram -> AnnProgram (Name, Level) Level
markLevels = freeToLevel . freeVars

freeToLevel :: AnnProgram Name FreeVars -> AnnProgram (Name, Level) Level
freeToLevel aProg = [(name, [], freeToLevel_Expr 0 [] aBody) | (name, [], aBody) <- aProg]

freeToLevel_Expr :: Level -> Assoc Name Level -> AnnExpr Name FreeVars -> AnnExpr (Name, Level) Level
freeToLevel_Expr lev mp (fv, AInt n) = (0, AInt n)
freeToLevel_Expr lev mp (fv, AConstr t n) = (0, AConstr t n)
freeToLevel_Expr lev mp (fv, AVar name) = (assFind mp name 0, AVar name)
freeToLevel_Expr lev mp (fv, APrim name aes) = (maximum $ map levelOfExpr aes', APrim name aes')
  where
    aes' = map (freeToLevel_Expr lev mp) aes
freeToLevel_Expr lev mp (fv, AApp ae1 ae2) = (max (levelOfExpr ae1') (levelOfExpr ae2'), AApp ae1' ae2')
  where
    ae1' = freeToLevel_Expr lev mp ae1
    ae2' = freeToLevel_Expr lev mp ae2
freeToLevel_Expr lev mp (fv, ALet [] ae) = freeToLevel_Expr lev mp ae
freeToLevel_Expr lev mp (fv, ALet aDefns ae) = (levelOfExpr ae', ALet aDefns' ae')
  where
    mpTemp = [(name, 0) | (name, _) <- aDefns] ++ mp
    maxLevel = maximum [freeSetToLevel mpTemp fvi | (_, (fvi, _)) <- aDefns]
    aDefns' = [((name, maxLevel), freeToLevel_Expr lev mp' (fvi, aei)) | (name, (fvi, aei)) <- aDefns]
    mp' = map fst aDefns' ++ mp
    ae' = freeToLevel_Expr lev mp' ae
freeToLevel_Expr lev mp (fv, ACase ae aAlts) = (freeSetToLevel mp fv, ACase ae' aAlts')
  where
    ae' = freeToLevel_Expr lev mp ae
    aAlts' = map (freeToLevel_Alt lev mp) aAlts
freeToLevel_Expr lev mp (fv, ALambda [arg] aBody) = (freeSetToLevel mp fv, ALambda [(arg, lev + 1)] aBody')
  where
    mp' = (arg, lev + 1) : mp
    aBody' = freeToLevel_Expr (lev + 1) mp' aBody
freeToLevel_Expr _ _ (_, ALambda _ _) = error "This cannot happen in `freeToLevel_Expr`!"

levelOfExpr :: AnnExpr (Name, Level) Level -> Level
levelOfExpr = fst

freeSetToLevel :: Assoc Name Level -> FreeVars -> Level
freeSetToLevel mp = maximum . (0 :) . map (\name -> assFind mp name 0) . Set.toList

freeToLevel_Alt :: Level -> Assoc Name Level -> AnnAlt Name FreeVars -> AnnAlt (Name, Level) Level
freeToLevel_Alt lev mp (t, names, e) = (t, binders, e')
  where
    binders = [(name, lev + 1) | name <- names]
    e' = freeToLevel_Expr (lev + 1) mp' e
    mp' = binders ++ mp
