{-# LANGUAGE TemplateHaskell #-}
-- A straddle ambiguity, with the uses in two typed splices.
module SpliceTypedStraddle where

import Macrame
import SpliceTypedStraddleLib (Meta (..))

withSplice :: Macro Decls
macro withSplice = [d|
    pure []
  |]

m :: Macro (Meta -> Expr)
macro m (Opt x) = x

y :: Integer
y = $$(const [|| 2 ||] (expand m (Opt 1) :: Integer))

z :: Integer
z = $$(const [|| 3 ||] (expand m (Opt 1) :: Integer))

expand withSplice

data Meta = Local
