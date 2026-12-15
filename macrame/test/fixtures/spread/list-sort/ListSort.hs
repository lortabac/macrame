-- Spreads in lists read against a list sort.
module ListSort where

import Macrame

joined :: Macro ([Expr] -> [Expr] -> [Expr])
macro joined xs ys = [spread xs, spread ys]

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

withFirst :: Macro (Expr -> [Expr] -> Expr)
macro withFirst x xs = expand allOf [x, spread xs]

inLambda :: Macro ([Expr] -> Expr)
macro inLambda xs = \x -> expand allOf [x, spread xs]

count :: Macro ([a] -> Expr)
macro count [] = 0 :: Int
macro count (_ : xs) = 1 + expand count xs

poly :: Macro ([Expr] -> Expr)
macro poly xs = expand count [spread xs]

viaJoined :: Macro ([Expr] -> Expr)
macro viaJoined xs = expand allOf (expand joined xs [True])

a :: Bool
a = expand withFirst True [1 < (2 :: Int), True]

b :: Bool -> Bool
b = expand inLambda [True]

c :: Int
c = expand poly [1, 2, 3]

d :: Bool
d = expand viaJoined [False]
