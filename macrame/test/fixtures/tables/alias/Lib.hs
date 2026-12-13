module Lib (swap, alias) where

import Macrame (Expr, Macro)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

-- Has the type of a macro, but no clauses.
alias :: Macro ((Expr, Expr) -> Expr)
alias = swap
