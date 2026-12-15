module ArityMismatch where

import Macrame (Expr, Macro)

f :: Macro (Expr -> Expr)
g :: Macro (Expr -> Expr -> Expr)

macro f x = x
macro f x y = x
macro g _x y = y
