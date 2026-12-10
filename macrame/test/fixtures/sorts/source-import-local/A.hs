-- S comes from B, which sees T only through A's boot file. Here T is
-- read from this module's syntax.
module A where

import B (S)
import Macrame (Expr, Macro)

data T = T Expr

m :: Macro (S -> Expr)
macro m _x = 1
