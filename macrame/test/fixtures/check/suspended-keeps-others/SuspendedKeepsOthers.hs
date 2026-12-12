-- A suspended macro hides only its own errors and those of the macros
-- and uses that involve it. The error of ok is still reported.
module SuspendedKeepsOthers where
import Macrame (Expr, Macro)
a :: Macro (Expr -> Exprr)
macro a x = x
b :: Macro Expr                 -- expands a: suspended
macro b = expand a 1 2
ok :: Macro (Expr -> Expr)      -- 0 patterns, 1 parameter
macro ok = 1
u = expand b 1
