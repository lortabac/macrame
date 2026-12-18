-- A use in an argument is a root: its code carries its own location.
module ArgumentRoot where

import Macrame

sumOf :: Macro (Expr -> Expr)
macro sumOf xs = sum xs

a, b :: Int
a = 1
b = 2

pair :: Macro Expr
macro pair = [a, b]

g :: Int -> Int
g a = expand sumOf (expand pair)
