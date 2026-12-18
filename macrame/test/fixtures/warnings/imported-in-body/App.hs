-- The import of Inc is used only in the body of a macro.
module App (twice) where

import Inc (inc)
import Macrame (Expr, Macro)

twice :: Macro (Expr -> Expr)
macro twice x = expand inc (expand inc x)
