module Utils.Heap where

import Utils.Address (Addr, aShow, aRemove)
import Utils.Assoc (Assoc, assFind, assLocate)

type Heap a = (Int, [Addr], Assoc Addr a)

hInitial :: Heap a
hInitial = (0, [1 ..], [])

hAlloc :: Heap a -> a -> (Heap a, Addr)
hAlloc (size, next : free, assoc) x = ((size + 1, free, (next, x) : assoc), next)

hUpdate :: Heap a -> Addr -> a -> Heap a
hUpdate (size, free, assoc) a x = (size, free, (a, x) : aRemove assoc a)

hFree :: Heap a -> Addr -> Heap a
hFree (size, free, assoc) a = (size - 1, a : free, aRemove assoc a)

hFind :: Heap a -> Addr -> a
hFind (_, _, assoc) a = assFind assoc a (error $ "Attempt to access nonexistent address " ++ aShow a ++ ".")

hLocate :: Eq a => Heap a -> a -> Maybe Addr
hLocate (_, _, assoc) = assLocate assoc

hSize :: Heap a -> Int
hSize (size, _, _) = size

hAssoc :: Heap a -> Assoc Addr a
hAssoc (_, _, assoc) = assoc
