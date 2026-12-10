module SuspendedAmbiguous where

import Macrame (Expr, Macro)
import One
import Two

m :: Macro (T -> Expr)
macro m _x = 1
