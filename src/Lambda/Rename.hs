module Lambda.Rename (renameLambda) where

import Utils.Rename
import Parser.Definitions

renameLambda :: String -> CoreProgram -> CoreProgram
renameLambda prefix = rename prefix gen

gen :: Updater Name
gen name name' = ((name, name'), name')
