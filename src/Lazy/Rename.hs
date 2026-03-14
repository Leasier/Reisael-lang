module Lazy.Rename (renameLazy) where

import Utils.Rename
import Parser.Definitions
import Lazy.Definitions

renameLazy :: String -> Program (Name, Level) -> Program (Name, Level)
renameLazy prefix = rename prefix gen

gen :: Updater (Name, Level)
gen (name, lev) name' = ((name, name'), (name', lev))
