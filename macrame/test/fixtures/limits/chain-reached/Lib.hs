module Lib (checked) where

import Helper (labelled)
import Macrame (Expr, Macro, Var)

checked :: Macro (Var -> Expr)
macro checked name = expand labelled [name]
