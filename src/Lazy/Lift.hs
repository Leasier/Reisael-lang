module Lazy.Lift (fullyLazyLift) where

import Parser.Definitions (CoreProgram)
import Lazy.Separate (separateLambdas)
import Lazy.Level (markLevels)
import Lazy.MFE (identifyMFEs)
import Lazy.Rename (renameLazy)
import Lazy.Dependency (dependency)
import Lazy.Float (float)

fullyLazyLift :: CoreProgram -> CoreProgram
fullyLazyLift = float . renameLazy "!" . identifyMFEs . markLevels . separateLambdas . dependency
