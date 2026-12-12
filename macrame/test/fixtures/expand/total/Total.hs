-- The first clause that matches wins. The last one takes anything.
module Total where

import Macrame (Expr, Macro)

total :: Macro (Expr -> Expr)
macro total [] = 0
macro total e = sum e

xs :: [Int]
xs = [4, 5]

a, b, c :: Int
a = expand total []
b = expand total [1, 2]
c = expand total xs
