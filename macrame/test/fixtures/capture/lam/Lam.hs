-- The lambda of one macro captures the name of another.
module Lam where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

lam :: Macro (Var -> Expr -> Expr)
macro lam v e = \v -> e

g :: ([Int] -> Int) -> Int
g = expand lam sum (expand sumOf [1, 2])
