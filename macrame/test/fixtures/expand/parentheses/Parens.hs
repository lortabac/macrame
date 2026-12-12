-- The result of a use and each argument stand as one term.
module Parens where

import Macrame (Expr, Macro)

double :: Macro (Expr -> Expr)
macro double x = x * 2

a, y, z, w :: Int
a = 1
y = expand double (a + 1)
z = expand double (negate a)
w = expand double (-1)
