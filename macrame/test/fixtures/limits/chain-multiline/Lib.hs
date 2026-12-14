module Lib (checked) where

import Macrame (Expr, Macro, Var)

labelled :: Macro ([Var] -> Expr)
macro labelled [] = 1

-- App's error quotes this use on one line.
checked :: Macro (Var -> Expr)
macro checked name =
  expand
    labelled
    [name]
