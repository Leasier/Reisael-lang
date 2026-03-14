module Lambda.Lift (lambdaLift) where

import Parser.Definitions
import Lambda.Rename (renameLambda)
import Lambda.FreeVars (freeVars)
import Lambda.Abstract (abstractCase, abstractJ)
import Lambda.Collect (collectSCs)

lambdaLift :: CoreProgram -> CoreProgram
lambdaLift = collectSCs . renameLambda "$" . abstractJ . freeVars . abstractCase . renameLambda "$$"
