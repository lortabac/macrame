-- Recursion with no base case, on a growing argument.
module TooDeep where

import Macrame (Expr, Macro)

deep :: Macro ([Expr] -> Expr)
macro deep xs = expand deep (1 : xs)

y :: Int
y = expand deep []
