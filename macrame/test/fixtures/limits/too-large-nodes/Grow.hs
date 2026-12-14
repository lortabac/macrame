-- The argument doubles at each step.
module Grow where

import Macrame (Expr, Macro)

grow :: Macro (Expr -> Expr)
macro grow x = expand grow (x + x)

y :: Int
y = expand grow 1
