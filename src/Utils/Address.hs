module Utils.Address (Addr, aNull, aIsNull, aShow, aRemove) where

type Addr = Int

aNull :: Addr
aNull = 0

aIsNull :: Addr -> Bool
aIsNull = (== 0)

aShow :: Addr -> String
aShow a = "#" ++ show a

aRemove :: [(Int, a)] -> Int -> [(Int, a)]
aRemove [] a = error ("Attempt to update or free nonexistent address " ++ aShow a)
aRemove ((a, x) : prs) a' = if a == a' then prs else (a, x) : aRemove prs a'
