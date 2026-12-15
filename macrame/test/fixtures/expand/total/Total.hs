-- The first clause that matches wins. The last one takes anything.
-- The tail is made a list expression again with [spread xs].
module Total where

import Macrame (Expr, Macro)

total :: Macro (Expr -> Expr)
macro total []       = 0
macro total (x : xs) = x + expand total [spread xs]
macro total e        = sum e          -- not a list written out

xs :: [Int]
xs = [4, 5]

a, b, c :: Int
a = expand total []
b = expand total [1, 2, 3]
c = expand total xs
