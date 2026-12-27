{-# LANGUAGE TemplateHaskell #-}
-- A use in a splice nested in a declaration an expansion generates,
-- in the group that defines the clause's name. GHC runs the splice
-- before the group's renamer hook, so the record waits for it.
module NestedSpliceInGeneratedCode where

import Language.Haskell.TH (integerL, litE)
import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro (Expr -> Decls)
macro gen e = [d|
    f :: Int
    f = $(const (litE (integerL 1)) e)
  |]

expand gen (let mySum = length in expand sumOf [1 :: Int, 2])

mySum :: [Int] -> Int
mySum = sum
