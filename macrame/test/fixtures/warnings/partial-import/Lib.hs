-- Two macros to import.
module Lib (other, swap) where

import Macrame (Expr, Macro)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

other :: Macro Expr
macro other = 0
