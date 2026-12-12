-- Uses of suspended macros: GHC reports the signatures, and nothing
-- else.
module HeldMacroUse where

import Macrame (Expr, Macro)

data Meta = Opt Feild

m :: Macro Exprr
macro m x = x

n :: Macro (Expr -> Expr)
macro n (x :@ Opt) = x

x = expand m 1

y = expand n 1 2

z = expand m 1 2

a :: Macro Expr
macro a = expand n 1 2
