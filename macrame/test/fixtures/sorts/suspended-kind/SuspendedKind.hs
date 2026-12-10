module SuspendedKind where

import Macrame (Expr, Macro)

twoArguments :: Macro Expr Expr
macro twoArguments = 1

applied :: Macro (Expr Expr)
macro applied = 1
