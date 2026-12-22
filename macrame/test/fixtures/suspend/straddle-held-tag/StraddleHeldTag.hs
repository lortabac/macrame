{-# LANGUAGE TemplateHaskell #-}
-- Like segment-straddle, with an ambiguous tag in the held use. Only
-- the name that suspended m is reported: the tag suspends nothing.
module StraddleHeldTag where

import Macrame
import StraddleHeldTagLib (Meta (..))
import StraddleHeldTagLib2 (Meta2 (..))

withSplice :: Macro Decls
macro withSplice = [d|
    pure []
  |]

m :: Macro (Meta -> Expr)
macro m _ = 1

y :: Int
y = expand m (1 :@ Opt)

expand withSplice

data Meta = Local
