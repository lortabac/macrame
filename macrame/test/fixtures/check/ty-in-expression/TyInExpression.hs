{-# LANGUAGE TemplateHaskellQuotes #-}

-- A use that gives a type in an expression, and one that gives an
-- expression in a type.
module TyInExpression where

import Macrame

typeOf :: Macro ((Expr ::: Ty) -> Ty)
macro typeOf _x = [t| Int |]

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

userAge :: Int
userAge = 1

y = expand typeOf (userAge :: Int)

z :: expand swap (1, 2)
z = 1
