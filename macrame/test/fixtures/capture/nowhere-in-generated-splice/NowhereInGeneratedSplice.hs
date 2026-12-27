{-# LANGUAGE TemplateHaskell #-}
-- A use in a splice an expansion generates, with the clause's name in
-- scope nowhere at top level: no error.
module NowhereInGeneratedSplice where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = mySum xs

gen :: Macro (Expr -> Decls)
macro gen e = [d|
    pure (const [] e)
  |]

expand gen (let mySum = length in expand sumOf [1 :: Int, 2])
