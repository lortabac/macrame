-- App uses checked, whose body expands labelled. No clause of
-- labelled matches.
module Lib (checked) where

import Macrame (Expr, Macro, Var)

labelled :: Macro ([Var] -> Expr)
macro labelled [] = 1

-- App's error quotes the line of this clause, from Lib's table, at
-- the position it has here. It is line 14, as in the example of a
-- chain.
checked :: Macro (Var -> Expr)
macro checked name = expand labelled [name]
