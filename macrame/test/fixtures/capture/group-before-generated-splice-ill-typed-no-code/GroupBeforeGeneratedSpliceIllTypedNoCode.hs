{-# LANGUAGE TemplateHaskell #-}
-- A use in a group before a splice an expansion generates, where the
-- captured local makes the group fail to typecheck. GHC goes on after
-- the type error, so the capture is reported too.
-- Without code.
module GroupBeforeGeneratedSpliceIllTypedNoCode where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro Decls
macro gen = [d|
    pure []
  |]

g :: Bool
g = let mySum = not in expand sumOf [True]

expand gen

mySum :: [Int] -> Int
mySum = sum
