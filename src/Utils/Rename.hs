module Utils.Rename (RenameState, Updater, rename) where

import Control.Monad.State
import Utils.Assoc
import Parser.Definitions

type RenameState = (Assoc Name Name, Int)
type Updater a = a -> Name -> ((Name, Name), a)

rename :: String -> Updater a -> Program a -> Program a
rename prefix gen prog = evalState (rename' prefix gen prog) ([], 0)

rename' :: String -> Updater a -> Program a -> State RenameState (Program a)
rename' prefix gen = mapM (renameSC prefix gen)

renameSC :: String -> Updater a -> Supercomb a -> State RenameState (Supercomb a)
renameSC prefix gen (name, args, body) = do
  body' <- renameExpr prefix gen body
  return (name, args, body')

renameExpr :: String -> Updater a -> Expr a -> State RenameState (Expr a)
renameExpr prefix gen (EInt n) = pure (EInt n)
renameExpr prefix gen (EConstr t n) = pure (EConstr t n)
renameExpr prefix gen (EVar name) = do
  (env, _) <- get
  return (EVar $ assFind env name name)
renameExpr prefix gen (EPrim name es) = do
  es' <- renameExprs prefix gen es
  return (EPrim name es')
renameExpr prefix gen (EApp e1 e2) = do
  e1' <- renameExpr prefix gen e1
  e2' <- renameExpr prefix gen e2
  return (EApp e1' e2')
renameExpr prefix gen (ELet defns body) = do
  (env, _) <- get
  let (binders, es) = unzip defns
  binders' <- renameOnes prefix gen binders
  es' <- renameExprs prefix gen es
  let defns' = zip binders' es'
  body' <- renameExpr prefix gen body
  (_, id) <- get
  put (env, id)
  return (ELet defns' body')
renameExpr prefix gen (ECase e alts) = do
  (env, _) <- get
  e' <- renameExpr prefix gen e
  alts' <- renameAlts prefix gen alts
  (_, id) <- get
  put (env, id)
  return (ECase e' alts')
renameExpr prefix gen (ELambda args body) = do
  (env, _) <- get
  args' <- renameOnes prefix gen args
  e' <- renameExpr prefix gen body
  (_, id) <- get
  put (env, id)
  return (ELambda args' e')

renameExprs :: String -> Updater a -> [Expr a] -> State RenameState [Expr a]
renameExprs prefix gen = mapM (renameExpr prefix gen)

renameOnes :: String -> Updater a -> [a] -> State RenameState [a]
renameOnes prefix gen = mapM (renameOne prefix gen)

renameOne :: String -> Updater a -> a -> State RenameState a
renameOne prefix gen binder = do
  name' <- generateName prefix
  let (pr, binder') = gen binder name'
  (env, id) <- get
  put (pr : env, id)
  return binder'

generateName :: String -> State RenameState Name
generateName prefix = do
  (env, id) <- get
  put (env, id + 1)
  return (prefix ++ show id)

renameAlts :: String -> Updater a -> [Alt a] -> State RenameState [Alt a]
renameAlts prefix gen = mapM (renameAlt prefix gen)

renameAlt :: String -> Updater a -> Alt a -> State RenameState (Alt a)
renameAlt prefix gen (t, binders, e) = do
  (env, _) <- get
  binders' <- renameOnes prefix gen binders
  e' <- renameExpr prefix gen e
  (_, id) <- get
  put (env, id)
  return (t, binders', e')
