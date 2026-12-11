-- Local variables spelled like a macro play no part in ordinary code.
-- A head variable takes precedence over a macro in its clause.
module LocalPrecedence where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

f1 swap = expand swap 1 2

g1 = expand swap (1, 2) + swap
  where
    swap = 3

p :: Macro (Macro (Expr -> Expr -> Expr) -> Expr)
macro p swap = expand swap 1 2
