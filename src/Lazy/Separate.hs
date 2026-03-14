module Lazy.Separate (separateLambdas) where

import Parser.Definitions

separateLambdas :: CoreProgram -> CoreProgram
separateLambdas prog = [(name, [], separateLambdas_Expr $ ELambda args body) | (name, args, body) <- prog]

separateLambdas_Expr :: CoreExpr -> CoreExpr
separateLambdas_Expr (EInt n) = EInt n
separateLambdas_Expr (EConstr t n) = EConstr t n
separateLambdas_Expr (EVar name) = EVar name
separateLambdas_Expr (EApp e1 e2) = EApp e1' e2'
  where
    e1' = separateLambdas_Expr e1
    e2' = separateLambdas_Expr e2
separateLambdas_Expr (EPrim name es) = EPrim name es'
  where
    es' = map separateLambdas_Expr es
separateLambdas_Expr (ELet defns e) = ELet defns' e'
  where
    defns' = [(name, separateLambdas_Expr ei) | (name, ei) <- defns]
    e' = separateLambdas_Expr e
separateLambdas_Expr (ECase e alts) = ECase e' alts'
  where
    e' = separateLambdas_Expr e
    alts' = [(t, args, separateLambdas_Expr ei) | (t, args, ei) <- alts]
separateLambdas_Expr (ELambda args body) = foldr (\ arg e -> ELambda [arg] e) body' args
  where
    body' = separateLambdas_Expr body
