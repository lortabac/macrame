-- Uses with the wrong number of arguments. The arguments are then not
-- checked.
module WrongNumberOfArguments where

import Macrame

swap :: Macro ((Expr, Expr) -> Expr)
macro swap (a, b) = (b, a)

answer :: Macro Expr
macro answer = 42

x = expand swap (1, 2) 3

y = expand answer 1

z = expand swap 1 2

w = expand later 1 2

later :: Macro (Expr -> Expr)
macro later e = e
