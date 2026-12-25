-- The result of a use, applied to something: the use is in
-- parentheses.
module ExamplePick where

import Macrame

pick :: Macro ((Expr, Expr) -> Expr)
macro pick (f, _) = f

x :: Int
x = 1

y :: Int
y = (expand pick (negate, abs)) x
