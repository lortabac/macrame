-- The clause's body is code: its names are recorded where the clause
-- is instantiated, so the error is at the inner use.
module ArgumentRootCode where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = case () of () -> sum xs

lam :: Macro (Var -> Expr -> Expr)
macro lam v e = \v -> e

g :: ([Int] -> Int) -> Int
g = expand lam sum (expand sumOf [1, 2])
