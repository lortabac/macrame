module SignatureClass where

import Macrame (Expr, Macro)

type S = Show

direct :: Macro (Show -> Expr)
macro direct _x = 1

synonym :: Macro (S -> Expr)
macro synonym _x = 1
