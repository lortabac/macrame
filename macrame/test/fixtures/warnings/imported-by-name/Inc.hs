-- A macro to pass by name.
module Inc (inc) where

import Macrame (Expr, Macro)

inc :: Macro (Expr -> Expr)
macro inc x = x + 1
