-- A name of a clause, spread into a list that goes on to another macro,
-- lands inside the scope of a local variable of the same name.
module SpreadListNames where

import Macrame

one :: Int
one = 1

names :: Macro [Var]
macro names = [one]

list :: Macro ([Expr] -> Expr)
macro list xs = [spread xs]

total :: Macro Expr
macro total = expand list [spread (expand names)]

f :: [Int]
f = let one = 2 in one : expand total
