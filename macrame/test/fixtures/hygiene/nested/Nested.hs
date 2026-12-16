-- Numbers are unique within one outermost use, roots in its arguments
-- included, and start again at the next use.
module Nested where

import Macrame

twice :: Macro (Expr -> Expr)
macro twice x = let y = x in y + y

quad :: Macro (Expr -> Expr)
macro quad x = expand twice (expand twice x)

a :: Int -> Int
a y = expand twice (expand twice y)

b :: Int -> Int
b y = expand quad y

c :: Int -> Int
c y = expand twice y

-- Two outermost uses in one expression: each starts at 1.
d :: Int -> Int
d y = expand twice y + expand twice y
