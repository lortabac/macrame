module SuspendedWithError where

import Macrame (Expr, Macro)

suspended :: Macro Exprr
macro suspended _x = 1

wrong :: Macro (Expr -> Expr)
macro wrong = 1
