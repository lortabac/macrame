-- A tag that two imports bring.
module AmbiguousTag where

import A
import B
import Macrame (Expr, Macro)

m1 :: Macro (Expr -> Expr)
macro m1 (x :@ Opt) = 1

m2 :: Macro (X -> Expr)
macro m2 Opt = 1
