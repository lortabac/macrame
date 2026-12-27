{-# LANGUAGE TemplateHaskell #-}
-- Two captures of one name: one before a splice an expansion generates,
-- which waits for the definition, and one after the definition. Each
-- is reported once.
module WaitingAndDirect where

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

h :: Int
h = let mySum = length in expand sumOf [3 :: Int]
