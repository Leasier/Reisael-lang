module Main (main) where

import System.Environment (getArgs)
import Parser.Parse (rparse)
import Compiler.Compile (compile)
import Libs.Prelude (prelude)
import Runner.Eval (eval, showResult)

main :: IO ()
main = do
  args <- getArgs
  case args of
    [src, dst] -> do
      text <- readFile src
      case showResult . eval . compile . (prelude ++) <$> rparse text of
        Nothing  -> putStrLn "Parse error :("
        Just res -> writeFile dst res
    _          -> do
      putStrLn "Usage: reisael <source-file> <showResult-file>"
