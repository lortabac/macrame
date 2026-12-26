-- A macro passed by name to a macro with sort variables.
module ExampleApplyTo where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

applyTo :: Macro (a -> Macro (a -> b) -> b)
macro applyTo x k = expand k x

y :: (Int, Int)
y = expand applyTo (1, 2) swap
