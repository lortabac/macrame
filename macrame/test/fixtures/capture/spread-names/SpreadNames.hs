-- A name of a clause, spread by another macro, lands inside the scope
-- of a local variable of the same name.
module SpreadNames where

import Macrame

one :: Int
one = 1

names :: Macro [Var]
macro names = [one]

total :: Macro Expr
macro total = [0, spread (expand names)]

f :: [Int]
f = let one = 2 in one : expand total
