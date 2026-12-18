module Lib (applyTo) where

import Macrame

applyTo :: Macro (Macro (Expr -> Expr) -> Expr -> Expr)
macro applyTo m x = expand m x
