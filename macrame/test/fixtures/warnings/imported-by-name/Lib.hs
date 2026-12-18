-- A macro that takes a macro.
module Lib (apply) where

import Macrame (Expr, Macro)

apply :: Macro (Macro (Expr -> Expr) -> Expr -> Expr)
macro apply m x = expand m x
