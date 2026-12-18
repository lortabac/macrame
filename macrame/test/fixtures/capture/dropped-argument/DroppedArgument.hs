-- A name in an argument the clause drops never lands.
module DroppedArgument where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

first :: Macro (Expr -> Expr -> Expr)
macro first x _ = x

f :: Int -> Int
f sum = expand first sum (expand sumOf [1, 2])
