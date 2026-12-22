{-# LANGUAGE TemplateHaskell #-}
-- A use in an argument that lands in a splice an expansion generates.
module InGeneratedSplice where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

gen :: Macro (Expr -> Decls)
macro gen e = [d|
    pure (const [] e)
  |]

expand gen (let sum = length in expand sumOf [1 :: Int, 2])
