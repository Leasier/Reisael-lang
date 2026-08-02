{-# LANGUAGE MultilineStrings #-}

module Main (main) where

import Parser.Lexer (rlex)
import Parser.Parse (parseExpr, rparse)
import Compiler.Compile (compile, compileSC)
import Compiler.Lambda (lambdaLift)
import Compiler.Lazy (fullyLazyLift, dependency)
import Runner.Eval (eval, showResultStats, showTrace)

testLexer :: String -> IO ()
testLexer = print . rlex

testExpr :: String -> IO ()
testExpr = print . parseExpr

testParser :: String -> IO ()
testParser = print . rparse

testCompileSC :: String -> IO ()
testCompileSC s = case rparse s of
  Just [sc] -> do
    putStrLn $ "\n" ++ s ++ "\n"
    print $ compileSC sc
  _ -> putStrLn "Parse error :("

testLambdaLift :: String -> IO ()
testLambdaLift s = handleParseError $ print . lambdaLift . fullyLazyLift <$> rparse s

handleParseError :: Maybe (IO ()) -> IO ()
handleParseError (Just x) = x
handleParseError Nothing  = putStrLn "Parse error :("

testProgram' :: String -> IO ()
testProgram' s = handleParseError $ putStrLn . showResultStats . eval . compile <$> rparse s

testProgram :: String -> IO ()
testProgram s = do
  putStrLn $ "! Source code !\n" ++ s ++ "\n"
  putStrLn "\nResults:"
  testProgram' s

testDependency :: String -> IO ()
testDependency s = handleParseError $ print . dependency <$> rparse s

testProgramTrace' :: String -> IO ()
testProgramTrace' s = handleParseError $ showTrace . eval . compile <$> rparse s

testProgramTrace :: String -> IO ()
testProgramTrace s = do
  putStrLn $ "\n" ++ s ++ "\n"
  putStrLn "\nTraces:"
  testProgramTrace' s
  putStrLn "\nResults:"
  testProgram' s

main :: IO ()
main = do
  putStrLn "<<< Lexer & Parser Tests >>>"

  putStrLn "--- Atomic expressions ---"
  testExpr "1"
  testExpr "x"
  testExpr "(233)"
  testExpr "(x01)"
  testExpr "(0x1)"
  testExpr "("
  testExpr ")"

  putStrLn "--- `expr1` terms ---"
  testExpr "x || f y"

  putStrLn "--- `expr2` terms ---"
  testExpr "f x && y"
  testExpr "x && f y || g 114 514 z"

  putStrLn "--- `expr3` terms ---"
  testExpr "x < y"
  testExpr "x <= y"
  testExpr "x > y"
  testExpr "x >= y"
  testExpr "x == y"
  testExpr "x != y"
  testExpr "(f x == (g h) y) != (123 > 456)"

  putStrLn "--- `expr4` terms ---"
  testExpr "x + y"
  testExpr "f x - g h y"
  testExpr "123 - 456 - z"

  putStrLn "--- `expr5` terms ---"
  testExpr "cpp + 3 * 5"
  testExpr "9 / 4 - a33"
  testExpr "233 / 455 / 998 * f x 2"

  putStrLn "--- `expr6` terms ---"
  testExpr "f x"
  testExpr "f x y"
  testExpr "(f x) y"
  testExpr "f (x y)"

  putStrLn "--- `expr7` terms ---"
  testExpr "~~~ f x"
  testExpr "f (~ p || q)"
  testExpr "f ~ (p && q)"

  putStrLn "--- Statement-like expressions ---"
  testExpr "let y = x + 3\nin f y"
  testExpr "case s of\n  | {0} -> 233\n  | {1} x xs -> append xs x\nend"
  testExpr "\\ x y z . (K x y) (K y z) (K z x)"

  putStrLn "--- Type constructors ---"
  testParser "Nil = Pack {0, 0};"
  testParser "Con = Pack {1, 2};"
  testParser "Dummy = Pack {114514, -1919810};"

  putStrLn "--- Definitions ---"
  testParser "x = p / q / (r + 777 * 999 - p / r);"

  putStrLn "--- Supercombinators ---"
  testParser "I x = x;"
  testParser "K x y = x;"
  testParser "S f g x = f x (g x);"

  putStrLn "--- Programs ---"
  testParser "foldl f e l = case l of\n  | {0} -> e\n  | {1} x xs -> foldl f (f e x) xs\nend;\nmain = foldl (\\ x y . x * 2 + y) 0 (Con 1 (Con 0 (Con 1 Nil)));"

  putStrLn "<<< CoreProgram Tests >>>"

  putStrLn "--- Basic operations ---"
  let text = "I x = x;"
  testCompileSC text
  -- let text = "main = 114 514;"
  -- let text = "main = K 1;"
  -- let text = "main = I;"
  let text = "main = I S K K 3;"
  testLambdaLift text
  testProgram text

  putStrLn "--- Let-in expressions ---"
  let text = "Y f = let\n    x = f x\n  in\n    x;"
  testCompileSC text
  let text = "main = let\n    temp = I S;\n    x = 3\n  in\n    temp K K x;"
  testProgram text
  let text = "f x y = let\n    a = Pair x b;\n    b = Pair y a\n  in\n    fst (snd (snd (snd a)));\nmain = f 114 514;"
  testProgram text

  putStrLn "--- Indirection nodes ---"
  let text = "main = twice twice I 114514;"
  testProgram text

  putStrLn "--- Arithmetic expressions ---"
  let text = "main = 1 * 2 + 3;"
  testCompileSC text
  let text = "main = K 0 (1 / 0);"
  testCompileSC text
  let text = "negate x = 0 - x;\nmain = negate (I 3);"
  testProgram text
  let text = "p = 11; q = 45; r = 14; x = p * q / (r - p / r);\nmain = p + q + r * x;"
  testProgram text

  putStrLn "--- Boolean expressions ---"
  let text = "main = if (True && False) 114514 1919810;";
  testProgram text
  let text = "main = if (or True False) 233 2333;";
  testProgram text

  putStrLn "--- Case-of expressions (Boolean operations) ---"
  let text = "main = if True 1 0;"
  testProgram text
  let text = "f x = x + 1;\nmain = f (case True of | {0} -> 114 | {1} -> 514 end);"
  testProgram text

  putStrLn "--- Comparison expressions ---"
  let text = """
gt x y = if (x > y) 114 514;
main = gt 5 3;
"""
  testProgram text
  let text = """
fact n = if (n == 0) 1 (n * fact (n - 1));
main = fact 10;
"""
  testProgram text

  putStrLn "--- Case-of expressions (Pair operations) ---"
  let text = "main = fst (snd (fst (Pair (Pair 1 (Pair 2 3)) 4)));"
  testProgram text

  putStrLn "--- Case-of expressions (List operations) ---"
  let text = "main = length Nil + length (Con 114514 Nil) + length (Con 11 (Con 45 (Con 14 Nil)));"
  testProgram text

  putStrLn "--- Lambda abstractions ---"
  let text = """
step x =
  let
    p = \\ y . Con y (p (x + y))
  in
    p 0;
main = index 5 (step 233);
"""
  testLambdaLift text
  testProgram text
  let text = """
f x y = Con y (f x (x + y));
step x = f x 0;
main = index 5 (step 233);
"""
  testLambdaLift text
  testProgram text
  let text = """
f x y =
  let
    g = \\ p . h p + x;
    h = \\ q . k + y + q;
    k = g y
  in
    g 4;
"""
  testLambdaLift text
  let text = """
f x =
  let
    g = \\ y .
      let
        a = b + y * snd c;
        b = x + 114;
        c = Pair a b
      in a * b
  in
    g (x * 514 + 1919);
main = f 810;
"""
  testDependency text
  testLambdaLift text
  testProgram text
  let text = """
f x =
  let
    g = \\ y .
      let
        h = y + 1;
        k = x + 2
      in
        h + k
  in
    g 4 + g 5;
main = f 114514;
"""
  testDependency text
  testLambdaLift text
  testProgram text

  putStrLn "--- Overall Test ---"
  let text = """
Zero = Pack {0, 0};
Succ = Pack {1, 1};

add x y =
  case x of
    | {0} -> y
    | {1} n -> Succ (add n y)
  end;

double n = add n n;

makeList n =
  case n of
    | {0} -> Nil
    | {1} m -> Con n (makeList m)
  end;

sumN xs =
  case xs of
    | {0} -> Zero
    | {1} y ys -> add y (sumN ys)
  end;

toInt n =
  case n of
    | {0} -> 0
    | {1} m -> toInt m + 1
  end;

loop = loop;

main =
  let
    n = Succ (Succ (Succ (Succ (Succ Zero))));
    big = makeList n;
    mapped = map double big;
    result = sumN mapped
  in
    toInt (K result loop);
"""
  testProgram text
  let text = """
main = primeSum 100;
primeSum n = sum (take n primes);
primes = sieve (from 2);
from n = Con n (from (n + 1));
sieve s =
  case s of
    | {0} -> Nil
    | {1} p xs -> Con p (sieve (filter (\\ x . x % p != 0) xs))
  end;
"""
  testLambdaLift text
  testProgram text
