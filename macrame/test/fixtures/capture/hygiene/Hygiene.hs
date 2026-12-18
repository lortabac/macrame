-- A binder of a body is renamed: it never captures a name.
module Hygiene where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

withSum :: Macro (Expr -> Expr)
macro withSum e = let sum = 0 :: Int in (sum, e)

h :: (Int, Int)
h = expand withSum (expand sumOf [1, 2])
