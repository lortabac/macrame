-- A variable where a list is needed: in ordinary code, and in a
-- clause.
module VariableAtList where

import Macrame

allOf :: Macro ([Expr] -> Expr)
macro allOf _xs = 1

xs :: [Bool]
xs = []

x = expand allOf xs

bad :: Macro (Expr -> Expr)
macro bad xs = expand allOf xs
