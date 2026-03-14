{-# LANGUAGE MultilineStrings #-}

module Libs.Prelude (prelude) where

import Parser.Definitions (CoreProgram)
import Parser.Parse (rparse)

preludeText :: String
preludeText = """
I = \\ x . x;
K = \\ x y . x;
K1 = \\ x y . y;
S = \\ f g x . f x (g x);

compose f g x = f (g x);
twice f = compose f f;

True  = Pack {1, 0};
False = Pack {0, 0};

if b t f =
  case b of
    | {1} -> t
    | {0} -> f
  end;
and b1 b2 =
  case b1 of
    | {1} -> b2
    | {0} -> False
  end;
or b1 b2 =
  case b2 of
    | {1} -> True
    | {0} -> False
  end;
not b =
  case b of
    | {1} -> False
    | {0} -> True
  end;

Pair = Pack {0, 2};

fst pr =
  case pr of
    | {0} x y -> x
  end;
snd pr =
  case pr of
    | {0} x y -> y
  end;

Nil = Pack {0, 0};
Con = Pack {1, 2};

length s =
  case s of
    | {0} -> 0
    | {1} x xs -> 1 + length xs
  end;
sum s =
  case s of
    | {0} -> 0
    | {1} x xs -> x + sum xs
  end;
index n s =
  case s of
    | {1} x xs -> if (n == 0) x (index (n - 1) xs)
  end;
take n s =
  case s of
    | {0} -> Nil
    | {1} x xs -> if (n <= 0) Nil (Con x (take (n - 1) xs))
  end;
map f s =
  case s of
    | {0} -> Nil
    | {1} x xs -> Con (f x) (map f xs)
  end;
filter f s =
  case s of
    | {0} -> Nil
    | {1} x xs ->
      let
        ys = filter f xs
      in
        if (f x) (Con x ys) ys
  end;
"""

prelude :: CoreProgram
prelude = case rparse preludeText of
  Nothing   -> error "Fail to parse module `prelude` :("
  Just prog -> prog
