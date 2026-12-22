{-# LANGUAGE TemplateHaskell #-}
-- A typed splice: GHC keeps its renamed code in the group.
module InTypedSplice where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

f :: Int
f = $$(let sum = length in const [|| 3 ||] (expand sumOf [1 :: Int, 2]))
