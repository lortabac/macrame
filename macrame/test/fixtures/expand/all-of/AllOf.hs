-- A recursive macro: the recursion stops at the base case. A ':' chain
-- whose tail expands to a list becomes a list.
module AllOf where

import Macrame (Expr, Macro)

allOf :: Macro ([Expr] -> Expr)
macro allOf [] = True
macro allOf (x : xs) = x && expand allOf xs

nil :: Macro [Expr]
macro nil = []

p, q, x0 :: Bool
p = True
q = False
x0 = True

ok :: Bool
ok = expand allOf [p, q]

none :: Bool
none = expand allOf []

chain :: Bool
chain = expand allOf (x0 : expand nil)
