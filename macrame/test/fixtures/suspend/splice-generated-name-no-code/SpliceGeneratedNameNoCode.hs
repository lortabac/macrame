{-# LANGUAGE TemplateHaskell #-}
-- m's signature names a type that a line of the module generates, so
-- GHC's renamer reports nothing and would run the splice. The plugin
-- reports the name first. Without code.
module SpliceGeneratedNameNoCode where

import Language.Haskell.TH (integerL, litE)
import Macrame

mkGen :: Macro (Con -> Decls)
macro mkGen T = [d| data T = T |]

m :: Macro (Gen -> Expr)
macro m _ = 1

expand mkGen Gen

y :: Integer
y = $(litE (integerL (expand m Gen)))
