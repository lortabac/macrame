module UnusedMacro (used) where

import Macrame (Expr, Macro)

used :: Macro Expr
macro used = 1

helper :: Macro Expr
macro helper = 2
