-- In module code, spread in the brackets that end a ':' chain is an
-- ordinary name, also in an argument.
module ListTailOrdinary where

import Macrame

spread :: Int -> Int
spread = (+ 1)

list :: Macro ([Expr] -> Expr)
macro list [] = []
macro list (x : xs) = x : expand list xs

a :: [Int]
a = 0 : [spread 1]

b :: [Int]
b = expand list (0 : [spread 1])
