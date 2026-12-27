{-# LANGUAGE TemplateHaskell #-}
-- A use in a splice an expansion generates, where the captured local
-- makes the splice fail to typecheck. GHC's error stops the module
-- before it reaches the definition: the capture is not reported.
-- Without code.
module DefinedAfterGeneratedSpliceIllTypedNoCode where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro (Expr -> Decls)
macro gen e = [d|
    pure (const [] e)
  |]

expand gen (let mySum = not in expand sumOf [True])

mySum :: [Int] -> Int
mySum = sum
