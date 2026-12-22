{-# LANGUAGE TemplateHaskell #-}
-- A straddle ambiguity, with the use in an ANN pragma.
module SpliceAnnStraddle where

import Macrame
import SpliceAnnStraddleLib (Meta (..))

withSplice :: Macro Decls
macro withSplice = [d|
    pure []
  |]

m :: Macro (Meta -> Expr)
macro m (Opt x) = x

y :: Integer
y = 2

{-# ANN y (expand m (Opt 1) :: Integer) #-}

expand withSplice

data Meta = Local
