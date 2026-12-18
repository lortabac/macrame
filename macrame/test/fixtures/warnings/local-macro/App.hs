-- Unexported macros used only by the module's own code.
module App (x, y) where

import Macrame (Expr, Macro)

inc :: Macro (Expr -> Expr)
macro inc v = v + 1

twice :: Macro (Expr -> Expr)
macro twice v = v * 2

apply :: Macro (Macro (Expr -> Expr) -> Expr -> Expr)
macro apply m v = expand m v

x :: Int
x = expand inc 1

y :: Int
y = expand apply twice 2
