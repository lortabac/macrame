-- Macros to import.
module Lib (plain, swap) where

import Macrame (Expr, Macro)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

plain :: Macro (Expr -> Expr)
macro plain x = x
