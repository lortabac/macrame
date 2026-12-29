-- Spreads of names and strings in an expression: arguments, list
-- elements, tuple parts, in a term and in opaque code.
module NamesInExpressions where

import Macrame

data Color = Red | Blue

one, two, three :: Int
one = 1
two = 2
three = 3

f :: a -> a -> a -> [a]
f a b c = [a, b, c]

vars :: Macro (Expr -> [Var] -> Expr)
macro vars x xs = (f x (spread xs), [x, spread xs], (x, spread xs))

varsLambda :: Macro ([Var] -> Expr)
macro varsLambda xs = \x -> (f x (spread xs), [x, spread xs], (x, spread xs))

cons :: Macro (Expr -> [Con] -> Expr)
macro cons x xs = (f x (spread xs), [x, spread xs], (x, spread xs))

consLambda :: Macro ([Con] -> Expr)
macro consLambda xs = \x -> (f x (spread xs), [x, spread xs], (x, spread xs))

strs :: Macro (Expr -> [Str] -> Expr)
macro strs x xs = (f x (spread xs), [x, spread xs], (x, spread xs))

strsLambda :: Macro ([Str] -> Expr)
macro strsLambda xs = \x -> (f x (spread xs), [x, spread xs], (x, spread xs))

rows :: Macro ([[Var]] -> Expr)
macro rows xss = each [f (spread xs) | xs <- xss]

type Three a = ([a], [a], (a, a, a))

v1 :: Three Int
v1 = expand vars 1 [two, three]

v2 :: Int -> Three Int
v2 = expand varsLambda [two, three]

v3 :: (Int -> Int -> [Int], [Int], Int)
v3 = expand vars 1 []

c1 :: Three Color
c1 = expand cons Red [Blue, Red]

c2 :: Color -> Three Color
c2 = expand consLambda [Blue, Red]

s1 :: Three String
s1 = expand strs "a" ["b", "c"]

s2 :: String -> Three String
s2 = expand strsLambda ["b", "c"]

r :: [[Int]]
r = expand rows [[one, two, three], [three, two, one]]
