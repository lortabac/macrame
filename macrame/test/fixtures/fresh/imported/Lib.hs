-- Macros with fresh lists, used from another module.
module Lib (outer, perElement) where

import Macrame

inner :: Macro (Expr -> Expr)
macro inner e = \b -> (e, b)

outer :: Macro ([Ty] -> Expr)
macro outer tys = \a -> expand inner a
  where _xs = freshLocals tys

perElement :: Macro ([[Ty]] -> Expr)
macro perElement tyss =
  each [ \a -> expand inner a | tys <- tyss, let _xs = freshLocals tys ]
