{-# LANGUAGE ParallelListComp #-}
{-# LANGUAGE TransformListComp #-}

-- Comprehension binders: in order, in parallel blocks, and around
-- then. The function after then sees the scope before the statements,
-- so its g is the module's.
module Comprehension where

import Macrame

pairs :: Macro (Expr -> Expr)
macro pairs xs = [ (x, y) | x <- xs, y <- xs, x < y ]

zipped :: Macro (Expr -> Expr)
macro zipped xs = [ (x, y) | x <- xs | y <- reverse xs ]

transformed :: Macro (Expr -> Expr)
macro transformed xs = [ (x, g) | x <- xs, g <- [()], then g ]

g :: [a] -> [a]
g = take 1

a :: [Int] -> [(Int, Int)]
a x = expand pairs x

b :: [Int] -> [(Int, Int)]
b y = expand zipped y

c :: [Int] -> [(Int, ())]
c x = expand transformed x
