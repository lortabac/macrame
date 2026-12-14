-- Uses that loop, and uses that look alike but don't.
module Cycle where

import Macrame (Expr, Macro)

loop :: Macro (Expr -> Expr)
macro loop x = expand loop x

ping :: Macro (Expr -> Expr)
macro ping x = expand pong x

pong :: Macro (Expr -> Expr)
macro pong x = expand ping x

-- The use of f in the argument is on f's chain.
f :: Macro (Expr -> Expr)
macro f x = expand g (expand f x)

g :: Macro (Expr -> Expr)
macro g x = x

pass :: Macro (Expr -> Expr)
macro pass x = x

h :: Macro (Expr -> Expr)
macro h x = x * 2

twice :: Macro (Expr -> Expr)
macro twice x = expand h x + expand h x

y1 :: Int
y1 = expand loop 1

y2 :: Int
y2 = expand ping 1

y3 :: Int
y3 = expand f 1

-- Reported at the use in the argument, once.
y4 :: Int
y4 = expand pass (expand loop 1)

-- Not cycles: the uses of h are side by side.
z1 :: Int
z1 = expand twice 1

z2 :: (Int, Int)
z2 = (expand h 1, expand h 1)
