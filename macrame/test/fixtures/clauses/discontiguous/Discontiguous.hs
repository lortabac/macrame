module Discontiguous where

import Macrame (Expr, Macro)

split :: Macro (Expr -> Expr)
macro split 1 = 1

other :: Int
other = 1

macro split x = x

a :: Macro Expr
b :: Macro Expr
macro a = 1
macro b = 2
macro a = 3

arity :: Macro (Expr -> Expr)
macro arity x = x

o2 :: Int
o2 = 2

macro arity x y = x

c :: Macro (Expr -> Expr)
macro = 1
macro c x = x
macro c y = y
