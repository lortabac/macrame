-- An argument is copied where the body uses it.
module Copies where

import Macrame (Expr, Macro)

addTwice :: Macro (Expr -> Expr)
macro addTwice x = x + x

expensive :: Int -> Int
expensive n = n * 1000

y :: Int
y = expand addTwice (expensive 1)
