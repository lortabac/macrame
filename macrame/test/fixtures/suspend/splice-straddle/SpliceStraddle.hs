{-# LANGUAGE TemplateHaskell #-}
-- Like suspend/segment-straddle, with the use in a splice.
module SpliceStraddle where

import Language.Haskell.TH (integerL, litE)
import Macrame
import SpliceStraddleLib (Meta (..))

withSplice :: Macro Decls
macro withSplice = [d|
    pure []
  |]

m :: Macro (Meta -> Expr)
macro m (Opt x) = x

y :: Integer
y = $(litE (integerL (expand m (Opt 1))))

expand withSplice

data Meta = Local
