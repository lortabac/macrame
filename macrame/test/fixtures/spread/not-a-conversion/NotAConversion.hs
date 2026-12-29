-- Only a spread in code takes a list of names: the list itself is
-- never a list of expressions, nor an expression.
module NotAConversion where

import Macrame

m :: Macro ([Expr] -> Expr)
macro m xs = [spread xs]

argument :: Macro ([Var] -> Expr)
macro argument vars = expand m vars

listBody :: Macro ([Var] -> [Expr])
macro listBody vars = vars

exprBody :: Macro ([Var] -> Expr)
macro exprBody vars = vars
