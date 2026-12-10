module AritySignature where

import Macrame (Expr, Macro)

one :: Macro (Expr -> Expr)
macro one _x _y = 1

zero :: Macro Expr
macro zero _x = 1
