-- A loop variable or a placeholder of a loop can't take a name already
-- in scope: one macro per case.
module BoundTwice where

import Macrame

headVariable :: Macro (Expr -> [Expr] -> Expr)
macro headVariable x xs = each [ x | x <- xs ]

wherePlaceholder :: Macro ([Var] -> Expr)
macro wherePlaceholder vs = each [ p | p <- vs ]
  where
    p = "x"

sameLoop :: Macro ([Expr] -> [Expr] -> Expr)
macro sameLoop xs ys = each [ x | x <- xs, x <- ys ]

enclosingLoop :: Macro ([[Expr]] -> Expr)
macro enclosingLoop xss = each [ each [ x | x <- xs ] | x <- xss, xs <- xss ]

letAndHead :: Macro (Var -> [Var] -> Expr)
macro letAndHead v vs = each [ v | w <- vs, let v = w ]

letAndLoop :: Macro ([Var] -> Expr)
macro letAndLoop vs = each [ w | w <- vs, let w = "x" ]

twoInOneLet :: Macro ([Var] -> Expr)
macro twoInOneLet vs = each [ p | v <- vs, let { p = v; p = "y" } ]

loopAndLet :: Macro ([Var] -> Expr)
macro loopAndLet vs = each [ p | let p = "x", p <- vs ]
