-- Loops in macros with sort variables: a loop variable of the clause's
-- own sort variable, and a comprehension as an argument of a use whose
-- sort variables are fixed by another argument.
module SortVariables where

import Macrame

double :: Macro (Expr -> Expr)
macro double x = x * 2

mapAll :: Macro (Macro (a -> Expr) -> [a] -> Expr)
macro mapAll f xs = each [ expand f x | x <- xs ]

doubled :: Macro ([Expr] -> Expr)
macro doubled xs = expand mapAll double (each [ x + 1 | x <- xs ])

a :: [Int]
a = expand mapAll double [1, 2]

b :: [Int]
b = expand doubled [3]
