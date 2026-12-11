-- A macro with sort variables passed by name.
module PassedPolymorphic where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

same :: Macro (a -> a)
macro same x = x

f :: Macro (Expr -> Expr)
macro f x = x

applyTo :: Macro (Expr -> Macro (Expr -> Expr) -> Expr)
macro applyTo x k = expand k x

x = expand applyTo 1 same
