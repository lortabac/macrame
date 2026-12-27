{-# LANGUAGE TemplateHaskell #-}
-- A use in a splice an expansion generates, with the clause's name
-- defined after that splice, in the same segment, without code.
module DefinedAfterGeneratedSpliceNoCode where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro (Expr -> Decls)
macro gen e = [d|
    pure (const [] e)
  |]

expand gen (let mySum = length in expand sumOf [1 :: Int, 2])

mySum :: [Int] -> Int
mySum = sum
