-- 13 uses deep, over the limit of 10 set in opts.
module MaxDepth where

import Macrame (Expr, Macro)

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

p :: Bool
p = True

y :: Bool
y = expand allOf [p, p, p, p, p, p, p, p, p, p, p, p]
