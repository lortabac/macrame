{-# LANGUAGE TemplateHaskell #-}
-- A use in a group before a splice an expansion generates, and a
-- renaming error in the group that defines the clause's name. GHC stops
-- before that group's renamer hook: the capture is not reported.
-- Without code.
module DefiningGroupRenameErrorNoCode where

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

mySum :: [Int] -> NotAType
mySum = sum
