-- A shape whose field type is a synonym in a cycle.
module CycleErrorShape where

import Macrame (Expr, Macro)

type A = B

type B = A

data Meta = Opt A

n :: Macro (Expr -> Expr)
macro n (x :@ Opt) = x
