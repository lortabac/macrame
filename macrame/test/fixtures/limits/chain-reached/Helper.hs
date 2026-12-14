module Helper (labelled) where

import Macrame (Expr, Macro, Var)

labelled :: Macro ([Var] -> Expr)
macro labelled [] = 1
