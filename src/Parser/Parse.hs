module Parser.Parse (parseExpr, rparse) where

import Parser.Definitions (CoreExpr, CoreProgram, app)
import Parser.Lexer (rlex)
import Parser.Parser (expr, rparser)

parseExpr :: String -> Maybe CoreExpr
parseExpr s = case rlex s of
  Nothing   -> Nothing
  Just toks -> case app expr toks of
    Just (e, []) -> Just e
    _            -> Nothing

rparse :: String -> Maybe CoreProgram
rparse s = do
  toks <- rlex s
  prog <- rparser toks
  return prog
