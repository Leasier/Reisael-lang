module Compiler.Compile (compile, compileSC) where

import Data.List (mapAccumL)
import Parser.Definitions
import Utils.Address
import Utils.Assoc
import Utils.Heap
import Compiler.Definitions
import Compiler.Lambda (lambdaLift)
import Compiler.Lazy (fullyLazyLift)
import Libs.Prelude (prelude)
import Libs.Primitive (primitives)

compile :: CoreProgram -> GMState
compile prog = (initialCode, [], [], [], h, f, stInitial)
  where
    (h, f) = buildInitialHeap $ lambdaLift $ fullyLazyLift (prelude ++ prog)

initialCode :: GMCode
initialCode = [PushGlobal "main", Unwind]

buildInitialHeap :: CoreProgram -> (GMHeap, GMGlobals)
buildInitialHeap prog = mapAccumL allocSC hInitial (compiledPRs ++ compiledSCs)
  where
    compiledPRs = map compilePR primitives
    compiledSCs = map compileSC prog

allocSC :: GMHeap -> GMCompiledSC -> (GMHeap, (Name, Addr))
allocSC h (name, argc, code) = (h', (name, a))
  where
    (h', a) = hAlloc h $ NGlobal argc code

compilePR :: Prim -> GMCompiledSC
compilePR (Prim name argc _ typ) = (name, argc,
  concatMap (\delta -> [Push delta, Reduce, GetBasic]) (reverse [0 .. argc - 1]) ++
  [CallPrim name, mkInstr typ, Update argc] ++
  (if argc == 0 then [] else [Pop argc]) ++
  [Unwind]
  )

mkInstr :: ResultType -> Instruction
mkInstr IntVal = MkInt
mkInstr BoolVal = MkBool

compileSC :: CoreSupercomb -> GMCompiledSC
compileSC (name, args, body) = (name, argc, compileR argc body $ createEnv args)
  where
    argc = length args

compileR :: Int -> GMCompiler
compileR d (ELet defns e) env =
    [Alloc n] ++
    concatMap (\(body, pos) -> compileC body env' ++ [Update pos]) prs ++
    compileR (d + n) e env'
  where
    n = length defns
    env' = createEnv (map fst defns) ++ argOffset n env
    prs = zip (map snd defns) [0 .. n - 1]
compileR d (ECase e alts) env = compileE e env ++ [CaseJump $ compileDR d alts env]
compileR d body env =
  compileE body env ++
  [Update d] ++
  (if d == 0 then [] else [Pop d]) ++
  [Unwind]

compileC :: GMCompiler
compileC (EInt n) _ = [PushInt n]
compileC (EConstr t n) _ = [PushGlobal $ showConstr t n]
compileC (EVar name) env
  | elem name $ assDomain env = [Push $ assFind env name (error "This cannot happen in `compileC`!")]
  | otherwise                 = [PushGlobal name]
compileC (EPrim name es) env = compileC (foldl EApp (EVar name) es) env
compileC (EApp e1 e2) env = compileC e2 env ++ compileC e1 (argOffset 1 env) ++ [MkApp]
compileC (ELet defns e) env =
    [Alloc n] ++
    concatMap (\(body, pos) -> compileC body env' ++ [Update pos]) prs ++
    compileC e env' ++
    [Slide n]
  where
    n = length defns
    env' = createEnv (map fst defns) ++ argOffset n env
    prs = zip (map snd defns) [0 .. n - 1]
compileC (ECase _ _) _ = error "`ECase` cannot exist in `compileC`!"
compileC (ELambda _ _) _ = error "`Elambda` cannot exist in `compileC`!"

compileE :: GMCompiler
compileE (EInt n) _ = [PushInt n]
compileE (EConstr t n) _ = [PushPack t n]
compileE (EPrim name es) env = compileB (EPrim name es) env ++ [mkInstr typ]
  where
    (_, _, typ) = primFind primitives name
compileE (ELet defns e) env =
    [Alloc n] ++
    concatMap (\(body, pos) -> compileC body env' ++ [Update pos]) prs ++
    compileE e env' ++
    [Slide n]
  where
    n = length defns
    env' = createEnv (map fst defns) ++ argOffset n env
    prs = zip (map snd defns) [0 .. n - 1]
compileE (ECase e alts) env = compileE e env ++ [CaseJump $ compileD alts env]
compileE e env = compileC e env ++ [Reduce]

compileB :: GMCompiler
compileB (EInt n) _ = [PushBasic n]
compileB (EPrim name es) env = concatMap (\e -> compileB e env) (reverse es) ++ [CallPrim name]
compileB (ELet defns e) env =
    [Alloc n] ++
    concatMap (\(body, pos) -> compileC body env' ++ [Update pos]) prs ++
    compileB e env' ++
    [Pop n]
  where
    n = length defns
    env' = createEnv (map fst defns) ++ argOffset n env
    prs = zip (map snd defns) [0 .. n - 1]
compileB e env = compileE e env ++ [GetBasic]

compileD :: [CoreAlt] -> GMEnv -> JumpMap
compileD alts env = [compileA alt env | alt <- alts]

compileA :: CoreAlt -> GMEnv -> (ConsTag, GMCode)
compileA (t, binders, e) env = (t, [Split n] ++ compileE e env' ++ [Slide n])
  where
    n = length binders
    env' = createEnv binders ++ argOffset n env

compileDR :: Int -> [CoreAlt] -> GMEnv -> JumpMap
compileDR d alts env = [compileAR d alt env | alt <- alts]

compileAR :: Int -> CoreAlt -> GMEnv -> (ConsTag, GMCode)
compileAR d (t, binders, e) env = (t, [Split n] ++ compileR (d + n) e env')
  where
    n = length binders
    env' = createEnv binders ++ argOffset n env
