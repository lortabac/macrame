-- In a clause, a term whose sort is a variable is only passed on.
module SortVariableClauses where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

same :: Macro (a -> a)
macro same x = x

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo x k = expand k x

relay :: Macro (a -> Macro (a -> b) -> b)
macro relay x k = expand applyTo x k

m1 :: Macro (a -> Expr)
macro m1 x = x + 1

m2 :: Macro (a -> Expr)
macro m2 x = expand swap x

m3 :: Macro (a -> (a, a))
macro m3 x = (x, 1)

m4 :: Macro (Expr -> Expr)
macro m4 x = expand x 1

m5 :: Macro (a -> Expr)
macro m5 x = expand applyTo x swap

m6 :: Macro (a -> Expr)
macro m6 x = expand same x

m7 :: Macro (Macro (Expr -> Expr) -> Expr)
macro m7 k = expand k 1 2

m8 :: Macro (c -> d -> Expr)
macro m8 x y = expand applyTo x y

m9 :: Macro (a -> [Expr])
macro m9 x = expand same x
