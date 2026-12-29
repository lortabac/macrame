-- A binder of the body never captures a name spread into a list that
-- goes on to another macro.
module ListNamesHygiene where

import Macrame

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

m :: Macro ([Var] -> Expr)
macro m vars = \x -> expand allOf [x, spread vars]

f :: Bool -> Bool -> Bool
f x = expand m [x]
