-- A macro to import.
module Lib (swap) where

import Macrame (Expr, Macro)

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)
