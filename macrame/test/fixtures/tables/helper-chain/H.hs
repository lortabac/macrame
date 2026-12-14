module H (h) where

import Macrame (Expr, Macro)

h :: Macro (Expr -> Expr)
macro h x = x * 2
