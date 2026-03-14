module Utils.Assoc (Assoc, assFind, assDomain, assLocate) where

type Assoc a b = [(a, b)]

assFind :: Eq a => Assoc a b -> a -> b -> b
assFind [] _ def = def
assFind ((x, y) : prs) x' def
  | x == x'   = y
  | otherwise = assFind prs x' def

assDomain :: Assoc a b -> [a]
assDomain = map fst

assLocate :: Eq b => Assoc a b -> b -> Maybe a
assLocate [] _ = Nothing
assLocate ((x, y) : prs) y'
  | y == y'   = Just x
  | otherwise = assLocate prs y'
