module Runner.GC (gcHeapSize, gc) where

import Data.List (mapAccumL)
import Utils.Address
import Utils.Heap
import Parser.Definitions
import Compiler.Definitions

gcHeapSize :: Int
gcHeapSize = 4096

type EvacuateState = (Addr, Addr, (GMHeap, GMHeap))

evacuateFrom :: (GMHeap, GMHeap) -> Addr -> ((GMHeap, GMHeap), Addr)
evacuateFrom hh' a = ((h1, h'1), a'1)
  where
    (a1, _, (h1, h'1)) = evacuateAutomata (a, 0, hh')
    NForward Done a'1 = hFind h1 a1

evacuateAutomata :: EvacuateState -> EvacuateState
evacuateAutomata state = case hFind h f of
    NForward prog f'     -> if prog == Done && b == aNull
                              then state
                              else evacuateStep state f' (hFind h b)
    NData (DConstr t as) -> constrStep state t as
    NApp a1 a2           -> appStep state a1 a2
    NInd a               -> indStep state a
    x                    -> otherStep state x
  where
    (f, b, (h, _)) = state

evacuateStep :: EvacuateState -> Addr -> Node -> EvacuateState
evacuateStep (a1, f, (h, h')) a1' (NForward (AppVisits 1) f') = evacuateAutomata (a2, f, (h1, h'1))
  where
    h1 = hUpdate h f (NForward (AppVisits 2) f')
    NApp b a2 = hFind h' f'
    h'1 = hUpdate h' f' (NApp a1' b)
evacuateStep (a2, f, (h, h')) a2' (NForward (AppVisits 2) f') = evacuateAutomata (f, b, (h1, h'1))
  where
    h1 = hUpdate h f (NForward Done f')
    NApp a1' b = hFind h' f'
    h'1 = hUpdate h' f' (NApp a1' a2')
evacuateStep (ak, f, (h, h')) ak' (NForward (ConstrVisits k n) f')
  | k < n  = case1
  | k == n = case2
  where
    NData (DConstr t temp) = hFind h' f'
    b = temp !! (k - 1)
    case1 = evacuateAutomata (aSk, f, (h1, h'1))
      where
        aSk = temp !! k
        h1 = hUpdate h f (NForward (ConstrVisits (k + 1) n) f')
        h'1 = hUpdate h' f' (NData (DConstr t (take (k - 1) temp ++ [ak', b] ++ drop (k + 1) temp)))
    case2 = evacuateAutomata (f, b, (h1, h'1))
      where
        h1 = hUpdate h f (NForward Done f')
        h'1 = hUpdate h' f' (NData (DConstr t (take (n - 1) temp ++ [ak'])))
evacuateStep (f, b, hh') _ _ = error ("Invaild GC state `" ++ show f ++ ", " ++ show b ++ ", " ++ show hh' ++ "`")

constrStep :: EvacuateState -> ConsTag -> [Addr] -> EvacuateState
constrStep (f, b, (h, h')) t [] = evacuateAutomata (f, b, (h1, h'1))
  where
    (h'1, f') = hAlloc h' (NData (DConstr t []))
    h1 = hUpdate h f (NForward Done f')
constrStep (f, b, (h, h')) t (a : as) = evacuateAutomata (a, f, (h1, h'1))
  where
    n = length as + 1
    (h'1, f') = hAlloc h' (NData (DConstr t (b : as)))
    h1 = hUpdate h f (NForward (ConstrVisits 1 n) f')

appStep :: EvacuateState -> Addr -> Addr -> EvacuateState
appStep (f, b, (h, h')) a1 a2 = evacuateAutomata (a1, f, (h1, h'1))
  where
    (h'1, f') = hAlloc h' (NApp b a2)
    h1 = hUpdate h f (NForward (AppVisits 1) f')

indStep :: EvacuateState -> Addr -> EvacuateState
indStep (f, b, (h, h')) 0 = evacuateAutomata (f, b, (h1, h'1))
  where
    (h'1, f') = hAlloc h' (NInd aNull)
    h1 = hUpdate h f (NForward Done f')
indStep (f, b, hh') a = evacuateAutomata (a, b, hh')

otherStep :: EvacuateState -> Node -> EvacuateState
otherStep (f, b, (h, h')) x = evacuateAutomata (f, b, (h1, h'1))
  where
    (h'1, f') = hAlloc h' x
    h1 = hUpdate h f (NForward Done f')

evacuateStackRoots :: (GMHeap, GMHeap) -> GMStack -> ((GMHeap, GMHeap), GMStack)
evacuateStackRoots = mapAccumL evacuateFrom

evacuateDumpItem :: (GMHeap, GMHeap) -> GMDumpItem -> ((GMHeap, GMHeap), GMDumpItem)
evacuateDumpItem hh' (c, s, vs) = (hh'1, (c, s', vs))
  where
    (hh'1, s') = evacuateStackRoots hh' s

evacuateDumpRoots :: (GMHeap, GMHeap) -> GMDump -> ((GMHeap, GMHeap), GMDump)
evacuateDumpRoots = mapAccumL evacuateDumpItem

evacuateGlobalRoots :: (GMHeap, GMHeap) -> GMGlobals -> ((GMHeap, GMHeap), GMGlobals)
evacuateGlobalRoots hh' f = (hh'1, zip names addrs')
  where
    (names, addrs) = unzip f
    (hh'1, addrs') = mapAccumL evacuateFrom hh' addrs

gc :: GMState -> GMState
gc state = putGlobals f' $ putHeap h'3 $ putDump d' $ putStack s' state
  where
    s = getStack state; d = getDump state; h = getHeap state; f = getGlobals state
    (hh'1, s') = evacuateStackRoots (h, hInitial) s
    (hh'2, d') = evacuateDumpRoots hh'1 d
    ((_, h'3), f') = evacuateGlobalRoots hh'2 f
