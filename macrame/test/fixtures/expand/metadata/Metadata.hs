-- Metadata passes from one macro to the next, and is erased only when
-- the whole use is expanded.
module Metadata where

import Macrame (Expr, Macro)

data Meta = Optional

x :: Int
x = 1

opt :: Macro Expr
macro opt = x :@ Optional

check :: Macro (Expr -> Expr)
macro check (_ :@ Optional) = True
macro check _ = False

outer :: Macro Expr
macro outer = expand check (expand opt)

a, b :: Bool
a = expand check (expand opt)
b = expand outer
