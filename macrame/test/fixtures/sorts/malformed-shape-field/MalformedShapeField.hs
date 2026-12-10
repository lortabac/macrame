module MalformedShapeField where

import Macrame (Expr, Macro)

data WithInt = WithInt Int

data WithArrow = WithArrow (Expr -> Expr)

data Inner = Inner {inner :: Expr}

data Outer = Outer Inner

withInt :: Macro (WithInt -> Expr)
macro withInt _x = 1

withArrow :: Macro (WithArrow -> Expr)
macro withArrow _x = 1

outer :: Macro (Outer -> Expr)
macro outer _x = 1
