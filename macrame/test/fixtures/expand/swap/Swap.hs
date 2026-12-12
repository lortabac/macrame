-- A tuple macro. The dump ends with the expanded binding.
module Swap where

import Macrame (Expr, Macro)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

x :: (Char, Int)
x = expand swap (1, 'c')
