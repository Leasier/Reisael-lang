module Compiler.Definitions where

import Parser.Definitions (Name, CoreExpr, ConsTag)
import Utils.Address (Addr)
import Utils.Assoc (Assoc)
import Utils.Heap (Heap) 

type GMState = (GMCode, GMStack, GMDump, GMVStack, GMHeap, GMGlobals, GMStats)

------ Code ------

type GMCode = [Instruction]

getCode :: GMState -> GMCode
getCode (c, _, _, _, _, _, _) = c

putCode :: GMCode -> GMState -> GMState
putCode c' (c, s, d, vs, h, f, st) = (c', s, d, vs, h, f, st)

data Instruction
  = PushGlobal Name
  | PushInt Int
  | Push Int
  | MkApp
  | Reduce
  | CallPrim Name
  | PushPack Int Int
  | CallPack Int Int
  | CaseJump JumpMap
  | Split Int
  | Alloc Int
  | Slide Int
  | Update Int
  | Pop Int
  | Unwind
  | PushBasic Int
  | GetBasic
  | MkInt
  | MkBool
  deriving (Eq, Show)

type JumpMap = Assoc ConsTag GMCode

------ Stack ------

type GMStack = [Addr]

getStack :: GMState -> GMStack
getStack (_, s, _, _, _, _, _) = s

putStack :: GMStack -> GMState -> GMState
putStack s' (c, s, d, vs, h, f, st) = (c, s', d, vs, h, f, st)

------ Dump ------

type GMDump = [GMDumpItem]
type GMDumpItem = (GMCode, GMStack, GMVStack)

getDump :: GMState -> GMDump
getDump (_, _, d, _, _, _, _) = d
putDump :: GMDump -> GMState -> GMState
putDump d' (c, s, d, vs, h, f, st) = (c, s, d', vs, h, f, st)

------ VStack ------

type GMVStack = [Int]

getVStack :: GMState -> GMVStack
getVStack (_, _, _, vs, _, _, _) = vs

putVStack :: GMStack -> GMState -> GMState
putVStack vs' (c, s, d, vs, h, f, st) = (c, s, d, vs', h, f, st)

------ Node ------

data Node
  = NData Data
  | NApp Addr Addr
  | NGlobal Int GMCode
  | NInd Addr
  | NForward Prog Addr
  deriving (Show, Eq)

data Data
  = DInt Int
  | DConstr ConsTag [Addr]
  deriving (Show, Eq)

data Prog
  = Done
  | AppVisits Int
  | ConstrVisits Int Int
  deriving (Show, Eq)

isDataNode :: Node -> Bool
isDataNode (NData _) = True
isDataNode _ = False

------ Heap ------

type GMHeap = Heap Node

getHeap :: GMState -> GMHeap
getHeap (_, _, _, _, h, _, _) = h
putHeap :: GMHeap -> GMState -> GMState
putHeap h' (c, s, d, vs, h, f, st) = (c, s, d, vs, h', f, st)

------ Globals ------

type GMGlobals = Assoc Name Addr

getGlobals :: GMState -> GMGlobals
getGlobals (_, _, _, _, _, f, _) = f
putGlobals :: GMGlobals -> GMState -> GMState
putGlobals f' (c, s, d, vs, h, f, st) = (c, s, d, vs, h, f', st)

------ Prims ------

type PrimBody = [Int] -> Either String Int
data Prim = Prim Name Int PrimBody ResultType
data ResultType
  = IntVal
  | BoolVal
  deriving (Show, Eq)

boolToTag :: Bool -> ConsTag
boolToTag True = 1
boolToTag False = 0

intToConstrBool :: ConsTag -> Data
intToConstrBool 0 = DConstr 0 []
intToConstrBool _ = DConstr 1 []

type GMPrims = [Prim]

primFind :: GMPrims -> Name -> (Int, PrimBody, ResultType)
primFind [] name = error $ "Attempt to access nonexistent primitive function `" ++ name ++ "`"
primFind ((Prim name' argc body typ) : xs) name
  | name' == name = (argc, body, typ)
  | otherwise     = primFind xs name

------ Statistics ------

type GMStats = Int

stInitial :: GMStats
stInitial = 0
stIncSteps :: GMStats -> GMStats
stIncSteps steps = steps + 1
stGetSteps :: GMStats -> Int
stGetSteps steps = steps

getStats :: GMState -> GMStats
getStats (_, _, _, _, _, _, st) = st
putStats :: GMStats -> GMState -> GMState
putStats st' (c, s, d, vs, h, f, st) = (c, s, d, vs, h, f, st')

appStats :: (GMStats -> GMStats) -> GMState -> GMState
appStats trans (c, s, d, vs, h, f, st) = (c, s, d, vs, h, f, trans st)

------ Compiler ------

type GMCompiledSC = (Name, Int, GMCode)

type GMCompiler = CoreExpr -> GMEnv -> GMCode

type GMEnv = Assoc Name Int

createEnv :: [Name] -> GMEnv
createEnv args = zip args [0 ..]

argOffset :: Int -> GMEnv -> GMEnv
argOffset delta = map (\(name, pos) -> (name, pos + delta))
