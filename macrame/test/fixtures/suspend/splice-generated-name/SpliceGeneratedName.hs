{-# LANGUAGE TemplateHaskell #-}
-- A known limit: m's signature names a type that a line of the module
-- generates, so GHC's renamer reports nothing. It runs the splice
-- around the stand-in before the plugin compares the names, and the
-- stand-in is run.
module SpliceGeneratedName where

import Language.Haskell.TH (integerL, litE)
import Macrame

mkGen :: Macro (Con -> Decls)
macro mkGen T = [d| data T = T |]

m :: Macro (Gen -> Expr)
macro m _ = 1

expand mkGen Gen

y :: Integer
y = $(litE (integerL (expand m Gen)))
