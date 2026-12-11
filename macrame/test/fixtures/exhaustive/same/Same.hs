module Same where

import Macrame

-- Only when both arguments are the same.
same :: Macro (Expr -> Expr -> Expr)
macro same _x _x = 1
