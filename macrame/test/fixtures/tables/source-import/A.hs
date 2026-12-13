module A (swap, y) where

import B (x)
import Macrame (Expr, Macro)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

y :: (Int, Int)
y = x
