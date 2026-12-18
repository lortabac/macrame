-- An operator is captured like a name.
module Operator where

import Macrame

(|+|) :: Int -> Int -> Int
a |+| b = a + b

plus :: Macro (Expr -> Expr -> Expr)
macro plus a b = a |+| b

f :: (Int -> Int -> Int) -> Int
f (|+|) = expand plus 1 2
