module Compiler.Lazy (fullyLazyLift, dependency) where

import Data.List (partition)
import qualified Data.Set as Set
import qualified Data.Map as Map
import Control.Monad.State
import Utils.Assoc
import Utils.Rename
import Parser.Definitions
import Compiler.Definitions
import Compiler.Lambda (freeVars, freeVarsOfDefn)

type Graph a = Map.Map a [a]

type FloatedDefn = (Level, [CoreDefn])

fullyLazyLift :: CoreProgram -> CoreProgram
fullyLazyLift = float . renameLazy "!" . identifyMFEs . markLevels . separateLambdas . dependency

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

separateLambdas :: CoreProgram -> CoreProgram
separateLambdas prog = [(name, [], separateLambdas_Expr $ ELambda args body) | (name, args, body) <- prog]

separateLambdas_Expr :: CoreExpr -> CoreExpr
separateLambdas_Expr (EInt n) = EInt n
separateLambdas_Expr (EConstr t n) = EConstr t n
separateLambdas_Expr (EVar name) = EVar name
separateLambdas_Expr (EApp e1 e2) = EApp e1' e2'
  where
    e1' = separateLambdas_Expr e1
    e2' = separateLambdas_Expr e2
separateLambdas_Expr (EPrim name es) = EPrim name es'
  where
    es' = map separateLambdas_Expr es
separateLambdas_Expr (ELet defns e) = ELet defns' e'
  where
    defns' = [(name, separateLambdas_Expr ei) | (name, ei) <- defns]
    e' = separateLambdas_Expr e
separateLambdas_Expr (ECase e alts) = ECase e' alts'
  where
    e' = separateLambdas_Expr e
    alts' = [(t, args, separateLambdas_Expr ei) | (t, args, ei) <- alts]
separateLambdas_Expr (ELambda args body) = foldr (\ arg e -> ELambda [arg] e) body' args
  where
    body' = separateLambdas_Expr body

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

renameLazy :: String -> Program (Name, Level) -> Program (Name, Level)
renameLazy prefix = rename prefix gen

gen :: Updater (Name, Level)
gen (name, lev) name' = ((name, name'), (name', lev))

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

