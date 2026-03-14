module Runner.Eval (eval, showResult, showResultStats, showTrace) where

import Prelude hiding (return)
import Data.List (mapAccumL)
import Parser.Definitions
import Utils.Address
import Utils.Assoc
import Utils.Heap
import Compiler.Definitions
import Libs.Primitive
import Runner.GC

eval :: GMState -> [GMState]
eval state = eval' (state, gcHeapSize)

eval' :: (GMState, Int) -> [GMState]
eval' (state, gcThreshold) = state : rest
  where
    rest | isFinal state = []
         | otherwise     = eval' $ updateBet (step state, gcThreshold)

isFinal :: GMState -> Bool
isFinal state = null (getCode state) && null (getDump state)

step :: GMState -> GMState
step state = dispatch i (putCode is state)
  where
    i : is = getCode state

dispatch :: Instruction -> GMState -> GMState
dispatch (PushGlobal name) = pushGlobal name
dispatch (PushInt n) = pushInt n
dispatch (Push n) = push n
dispatch MkApp = mkApp
dispatch Reduce = reduce
dispatch (CallPrim name) = callPrim name
dispatch (PushPack t n) = pushPack t n
dispatch (CallPack t n) = callPack t n
dispatch (CaseJump mp) = caseJump mp
dispatch (Split n) = split n
dispatch (Alloc n) = alloc n
dispatch (Slide n) = slide n
dispatch (Update n) = update n
dispatch (Pop n) = pop n
dispatch Unwind = unwind
dispatch (PushBasic n) = pushBasic n
dispatch GetBasic = getBasic
dispatch MkInt = mkInt
dispatch MkBool = mkBool

pushGlobal :: Name -> GMState -> GMState
pushGlobal name state = putStack (a : getStack state) state
  where
    a = assFind (getGlobals state) name (error ("Runtime error: undeclared global identifier `" ++ name ++ "`."))

pushInt :: Int -> GMState -> GMState
pushInt n state = putHeap h' $ putStack (a : getStack state) state
  where
    h = getHeap state
    dt = NData $ DInt n
    (h', a) = case hLocate h dt of
      Nothing -> hAlloc h dt
      Just a0 -> (h, a0)

push :: Int -> GMState -> GMState
push n state = putStack (a : as) state
  where
    as = getStack state
    a = as !! n

mkApp :: GMState -> GMState
mkApp state = putHeap h' $ putStack (a : as) state
  where
    a1 : a2 : as = getStack state
    (h', a) = hAlloc (getHeap state) (NApp a1 a2)

reduce :: GMState -> GMState
reduce state = putVStack [] $ putDump ((c, as, vs) : d) $ putStack [a] $ putCode [Unwind] state
  where
    c = getCode state; a : as = getStack state; d = getDump state; vs = getVStack state

callPrim :: Name -> GMState -> GMState
callPrim name state
    | length vs >= argc = case body args of
        Left msg  -> error msg
        Right res -> putVStack (res : xs) state
    | otherwise         = error "Partial applications of primitives are not supported now :("
  where
    vs = getVStack state
    (argc, body, _) = primFind primitives name
    (args, xs) = splitAt argc vs

pushPack :: Int -> Int -> GMState -> GMState
pushPack t n state = putGlobals f' $ putHeap h' $ putCode (PushGlobal name : c) state
  where
    c = getCode state; h = getHeap state; f = getGlobals state
    name = showConstr t n
    ((h', a), f')
      | elem name $ assDomain f = ((h, assFind f name $ error "This cannot happen in `pushPack`!"), f)
      | otherwise               = (hAlloc h $ NGlobal n (
        [CallPack t n, Update n] ++
        (if n == 0 then [] else [Pop n]) ++
        [Unwind]), (name, a) : f)

callPack :: Int -> Int -> GMState -> GMState
callPack t n state = putStack (a : s) $ putHeap h' state
  where
    s = getStack state; h = getHeap state
    args = take n s
    (h', a) = hAlloc h $ NData (DConstr t args)

caseJump :: JumpMap -> GMState -> GMState
caseJump mp state = putCode (caseCode ++ c) state
  where
    c = getCode state; s = getStack state; h = getHeap state
    t = pickTag $ hFind h (head s)
    caseCode
      | elem t $ assDomain mp = assFind mp t $ error "This cannot happen in `caseJump`!"
      | otherwise             = error ("Runtime error: unknown type constructor tag `" ++ show t ++ "`")

pickTag :: Node -> ConsTag
pickTag (NData (DConstr t _)) = t
pickTag _ = error "Runtime error: attempt to apply a case expression to an object that was not constructed using `Pack`."

split :: Int -> GMState -> GMState
split n state
    | n == n'   = putStack (args ++ as) state
    | otherwise = error ("Runtime error: wrong amount of arguments (given " ++ show n' ++ ", expected " ++ show n ++ ").")
  where
    a : as = getStack state; h = getHeap state
    NData (DConstr _ args) = hFind h a
    n' = length args

alloc :: Int -> GMState -> GMState
alloc n state = putHeap h' $ putStack (vs ++ s) state
  where
    s = getStack state; h = getHeap state
    (h', vs) = mapAccumL (\hCur _ -> hAlloc hCur (NInd aNull)) h [1 .. n]

slide :: Int -> GMState -> GMState
slide n state = putStack (a : drop n as) state
  where
    a : as = getStack state

update :: Int -> GMState -> GMState
update n state = putStack as $ putHeap (hUpdate h top (NInd a)) state
  where
    a : as = getStack state; h = getHeap state
    top = as !! n

pop :: Int -> GMState -> GMState
pop n state = putStack (drop n $ getStack state) state

unwind :: GMState -> GMState
unwind state
    | null $ getCode state = newState (hFind h $ head s) state
    | otherwise            = error "Extra code remains after an `Unwind` call."
  where
    s = getStack state; h = getHeap state

newState :: Node -> GMState -> GMState
newState (NData _) state
    | length s == 1 = caseDump d
    | otherwise     = error "Attempt to applicate a number to something else."
  where
    s = getStack state; d = getDump state
    caseDump [] = state
    caseDump ((c, s', vs) : d') = putVStack vs $ putDump d' $ putStack (head s : s') $ putCode c state
newState (NApp a1 _) state = putStack (a1 : s) $ putCode [Unwind] state
  where
    s = getStack state
newState (NGlobal argc code) state
    | length s >= argc + 1 = rearrangeStack argc $ putCode code state
    | otherwise            = caseDump d
  where
    s = getStack state; d = getDump state
    caseDump [] = error "Partial applications are not supported as results now :("
    caseDump ((c, as, vs) : d') = putVStack vs $ putDump d' $ putStack (last s : as) $ putCode c state
newState (NInd a) state = putStack (a : tail s) $ putCode [Unwind] state
  where
    s = getStack state
newState (NForward _ _) _ = error "Unexpected `NForward` node outside `gc`."

rearrangeStack :: Int -> GMState -> GMState
rearrangeStack argc state = putStack s' state
  where
    s = getStack state; h = getHeap state
    apps = take argc $ tail s; as = drop argc s
    s' = map (getArg . hFind h) apps ++ as

getArg :: Node -> Addr
getArg (NApp _ a2) = a2

pushBasic :: Int -> GMState -> GMState
pushBasic n state = putVStack (n : vs) state
  where
    vs = getVStack state

getBasic :: GMState -> GMState
getBasic state = putVStack (n : vs) $ putStack as state
  where
    a : as = getStack state; vs = getVStack state; h = getHeap state
    n = getInt $ getData $ hFind h a

getData :: Node -> Data
getData (NData dt) = dt

getInt :: Data -> Int
getInt (DInt n) = n
getInt _ = error "Runtime error: integers are required for arithmetic operands."

mkInt :: GMState -> GMState
mkInt state = putHeap h' $ putStack (a : s) state
  where
    s = getStack state; vs = getVStack state; h = getHeap state
    (h', a) = hAlloc h $ NData (DInt (head vs))

mkBool :: GMState -> GMState
mkBool state = putHeap h' $ putStack (a : s) state
  where
    s = getStack state; vs = getVStack state; h = getHeap state
    (h', a) = hAlloc h $ NData (intToConstrBool (head vs))

updateBet :: (GMState, Int) -> (GMState, Int)
updateBet (state, gcThreshold) = (appStats stIncSteps state', gcThreshold')
  where
    h = getHeap state
    (state', gcThreshold') =
      if hSize h > gcThreshold
        then (gc state, gcThreshold + gcHeapSize)
        else (state, gcThreshold)

showResult :: [GMState] -> String
showResult states = show $ case hFind h (head s) of
    NData (DInt n)      -> n
    NData (DConstr _ _) -> error "Constructors are not supported as results now :("
    _                   -> error "This cannot happen in `showResult`!"
  where
    result = last states
    s = getStack result; h = getHeap result

showResultStats :: [GMState] -> String
showResultStats states = "Heap size: " ++ show (hSize h) ++ "\nStatistics: " ++ show (hFind h (head s), st) ++ "\n"
  where
    result = last states
    s = getStack result; h = getHeap result; st = getStats result

showTrace :: [GMState] -> IO ()
showTrace = mapM_ (putStrLn . showState)
  where
    showState state =
      "Code: " ++ show c ++
      "\nStack: " ++ show s ++
      "\nDump: " ++ show d ++
      "\nVStack: " ++ show vs ++
      "\nHeap: " ++ showHeap h ++
      "\nGlobals: " ++ show f ++
      "\nStats: " ++ show st ++
      "\n--------------------"
      where
        c = getCode state; s = getStack state; d = getDump state; vs = getVStack state
        h = getHeap state; f = getGlobals state; st = getStats state
    showHeap h =
      "\n  * size: " ++ show (hSize h) ++ ";\n  * nodes: " ++ show (hAssoc h)
