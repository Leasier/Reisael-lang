module Lazy.Dependency (dependency) where

import qualified Data.Set as Set
import qualified Data.Map as Map
import Control.Monad.State
import Parser.Definitions
import Lambda.Definitions
import Lambda.FreeVars

type Graph a = Map.Map a [a]

dependency :: CoreProgram -> CoreProgram
dependency = depends . freeVars

depends :: AnnProgram Name FreeVars -> CoreProgram
depends prog = [(name, args, dependencyExpr body) | (name, args, body) <- prog]

dependencyExpr :: AnnExpr Name FreeVars -> CoreExpr
dependencyExpr (fv, AInt n) = EInt n
dependencyExpr (fv, AConstr t n) = EConstr t n
dependencyExpr (fv, AVar name) = EVar name
dependencyExpr (fv, APrim name es) = EPrim name es'
  where
    es' = map dependencyExpr es
dependencyExpr (fv, AApp e1 e2) = EApp e1' e2'
  where
    e1' = dependencyExpr e1
    e2' = dependencyExpr e2
dependencyExpr (fv, ALet defns e) = foldr makeLet e' defnGroups
  where
    names = map binderOfDefn defns
    es' = map (dependencyExpr . exprOfDefn) defns
    nameExprMap = Map.fromList $ zip names es'
    nameSet = Set.fromList names
    fvs = map (Set.toList . Set.intersection nameSet . freeVarsOfDefn) defns
    binders = zip names fvs
    graph = generateGraph [(v, u) | (u, fvi) <- binders, v <- fvi]
    rev_graph = generateGraph [(u, v) | (u, fvi) <- binders, v <- fvi]
    defnGroupNames = kosaraju graph rev_graph names
    defnGroups = map (map (putExpr nameExprMap)) defnGroupNames
    e' = dependencyExpr e
dependencyExpr (fv, ACase e alts) = ECase e' alts'
  where
    e' = dependencyExpr e
    alts' = [(t, binders, dependencyExpr ei) | (t, binders, ei) <- alts]
dependencyExpr (fv, ALambda binders e) = ELambda binders e'
  where
    e' = dependencyExpr e

makeLet :: [CoreDefn] -> CoreExpr -> CoreExpr
makeLet [] e = e
makeLet defns e = ELet defns e

binderOfDefn :: AnnDefn Name FreeVars -> Name
binderOfDefn = fst

exprOfDefn :: AnnDefn Name FreeVars -> AnnExpr Name FreeVars
exprOfDefn = snd

generateGraph :: Ord a => [(a, a)] -> Graph a
generateGraph = foldr appendEdge Map.empty

appendEdge :: Ord a => (a, a) -> Graph a -> Graph a
appendEdge (u, v) graph = Map.insert u (v : getEdges graph u) graph

getEdges :: Ord a => Graph a -> a -> [a]
getEdges graph u = case Map.lookup u graph of
  Nothing    -> []
  Just edges -> edges

kosaraju :: Ord a => Graph a -> Graph a -> [a] -> [[a]]
kosaraju graph graphRev nodes = sccs
  where
    order = evalState (traverseOriginal graph nodes) Set.empty
    sccs = evalState (traverseReverse graphRev order) Set.empty

traverseOriginal :: Ord a => Graph a -> [a] -> State (Set.Set a) [a]
traverseOriginal graph nodes = concat <$> mapM (dfs graph) nodes

traverseReverse :: Ord a => Graph a -> [a] -> State (Set.Set a) [[a]]
traverseReverse graph order = mapM (dfs graph) $ reverse order

dfs :: Ord a => Graph a -> a -> State (Set.Set a) [a]
dfs graph u = do
  vis <- get
  if Set.member u vis
    then return []
    else do
      let vis' = Set.insert u vis
      put vis'
      order <- mapM (dfs graph) $ getEdges graph u
      return (concat order ++ [u])

putExpr :: Map.Map Name CoreExpr -> Name -> CoreDefn
putExpr mp name = case Map.lookup name mp of
  Nothing -> error "This cannot happen in `putExpr`!"
  Just e  -> (name, e)
