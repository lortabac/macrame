{-# LANGUAGE TemplateHaskell #-}
-- A use in a group before a splice an expansion generates, with the
-- clause's name defined after that splice, in the same segment,
-- without code.
module GroupBeforeGeneratedSpliceNoCode where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro Decls
macro gen = [d|
    pure []
  |]

g :: Int
g = let mySum = length in expand sumOf [1 :: Int, 2]

expand gen

mySum :: [Int] -> Int
mySum = sum
