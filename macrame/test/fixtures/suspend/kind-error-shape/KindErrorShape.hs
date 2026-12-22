-- A shape whose field has the wrong kind: the plugin reports it at each
-- tag that reaches the shape.
module KindErrorShape where

import Macrame

data Meta = Opt (Expr Expr)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

n :: Macro (Expr -> Expr)
macro n (x :@ Opt) = x

z :: (Int, Int)
z = expand swap (1 :@ Opt, 2)
