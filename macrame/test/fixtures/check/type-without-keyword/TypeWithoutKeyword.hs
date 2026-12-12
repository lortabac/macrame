-- A type written in an expression without 'type'.
module TypeWithoutKeyword where

import Macrame

h :: Macro (Ty -> Expr)
macro h _t = 1

t1 = expand h (Maybe Int)

t2 = expand h 3
