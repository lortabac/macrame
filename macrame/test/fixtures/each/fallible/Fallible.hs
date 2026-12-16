-- A generator pattern can't fail on an element of its list: one macro
-- per case.
module Fallible where

import Macrame

data Meta = Note

data Shape = Round Expr | Square Expr

metadata :: Macro ([Expr] -> Expr)
macro metadata xs = each [ x | x :@ Note <- xs ]

test :: Macro ([Expr] -> Expr)
macro test xs = each [ 1 | 0 <- xs ]

repeated :: Macro ([(Expr, Expr)] -> Expr)
macro repeated ps = each [ x | (x, x) <- ps ]

listOfTwo :: Macro ([[Expr]] -> Expr)
macro listOfTwo xss = each [ a + b | [a, b] <- xss ]

cons :: Macro ([[Expr]] -> Expr)
macro cons xss = each [ p | p : _ <- xss ]

oneTag :: Macro ([Shape] -> Expr)
macro oneTag ss = each [ r | Round r <- ss ]
