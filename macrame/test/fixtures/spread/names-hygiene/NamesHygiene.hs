-- A binder of the body never captures a spread name.
module NamesHygiene where

import Macrame

f :: Int -> Int -> Int
f a b = a - b

m :: Macro ([Var] -> Expr)
macro m vars = \x -> f x (spread vars)

g :: Int -> Int -> Int
g x = expand m [x]
