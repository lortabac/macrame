-- Many uses side by side: the count passes the limit set in opts
-- while the chain stays two deep.
module Fan where

import Macrame (Expr, Macro)

h :: Macro (Expr -> Expr)
macro h x = x * 2

fan :: Macro (Expr -> Expr)
macro fan x = expand h x + expand h x + expand h x + expand h x + expand h x + expand h x

y :: Int
y = expand fan 1
