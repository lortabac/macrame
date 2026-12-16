-- expand can't be a loop variable or a placeholder of a loop: one macro
-- per case.
module KeywordBinder where

import Macrame

variable :: Macro ([Expr] -> Expr)
macro variable xs = each [ 1 | expand <- xs ]

placeholder :: Macro ([Var] -> Expr)
macro placeholder vs = each [ v | v <- vs, let expand = "x" ]
