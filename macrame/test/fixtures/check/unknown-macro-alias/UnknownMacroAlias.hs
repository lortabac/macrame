-- A value defined as a macro is not a macro.
module UnknownMacroAlias where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

alias = swap

x = expand alias (1, 2)

m :: Macro Expr
macro m = expand alias (1, 2)
